#!/usr/bin/env python3
"""One serial tool queue with independent resource and absolute-deadline guards."""
import argparse
import ctypes
import fcntl
import hashlib
import json
import os
from pathlib import Path
import signal
import subprocess
import sys
import time

from termination_monitor import (atomic_write, descendants, live_identity, read_rows,
                                 stamp, stop_children, verify_inputs)
from termination_parallel_resources import (MemoryGroup, capabilities, sample_processes,
                                           topology_snapshot, validate_resources,
                                           system_memory_snapshot, memory_guard_reason)


def reap_orphans(exclude):
    children = Path(f'/proc/{os.getpid()}/task/{os.getpid()}/children')
    for pid in map(int, children.read_text().split()):
        if pid not in exclude:
            try:
                os.waitpid(pid, os.WNOHANG)
            except ChildProcessError:
                pass


def fixed_config(run, marker):
    config = json.loads((run/'config.json').read_text())
    digest = hashlib.sha256(json.dumps(config, sort_keys=True).encode()).hexdigest()
    if marker.exists() and marker.read_text().strip() != digest:
        raise ValueError('Configuration changed; use a new experiment directory')
    verify_inputs(run)
    atomic_write(marker, digest+'\n')
    return config


def run_worker(run, tool):
    run = Path(run).resolve()
    directory = run/'tools'/tool
    (directory/'logs').mkdir(parents=True, exist_ok=True)
    state = dict(tool=tool, state='starting', pid=os.getpid(),
                 start_ticks=live_identity(os.getpid()), updated_at=stamp(), reason=None,
                 boot_id=Path('/proc/sys/kernel/random/boot_id').read_text().strip())
    child, group = None, None
    stopped = False

    def publish(**changes):
        state.update(changes, updated_at=stamp())
        atomic_write(directory/'worker-state.json', json.dumps(state, ensure_ascii=False, indent=2)+'\n')

    def request_stop(*_):
        nonlocal stopped
        stopped = True

    with (directory/'worker.lock').open('a') as lock:
        try:
            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            # Never overwrite the state of a live owner of this lock.
            return 2
        try:
            config = fixed_config(run, directory/'config.sha256')
            deadline = config['deadline_epoch']
            publish(deadline_epoch=deadline, memory_mode=config['memory_mode'])
            if time.time() >= deadline:
                publish(state='deadline_reached', reason='absolute deadline')
                return 1
            if (run/'stop.request').exists() or (directory/'stop.request').exists():
                publish(state='stopped', reason='stop.request before launch')
                return 1
            validate_resources(config, topology_snapshot(), capabilities(config.get('cgroup_root')))
            if config['memory_mode'] == 'system_watchdog':
                reason=memory_guard_reason(system_memory_snapshot(), config['memory_guard'])
                if reason:
                    publish(state='resource_limited',reason=reason)
                    return 1
            spec = config['tools'][tool]
            poll = config.get('poll_seconds', 1.)
            if not 0 < poll <= 1:
                raise ValueError('poll_seconds must be in (0, 1]')
            if len(set(config['symbols'])) != len(config['symbols']):
                raise ValueError('Duplicate configured symbol')
            for row in read_rows(directory/'results.tsv'):
                if row['tool'] != tool or row['symbol'] not in config['symbols']:
                    raise ValueError('Foreign result row')
            if config['memory_mode'] == 'cgroup':
                group = MemoryGroup(config['cgroup_root'], run.name, tool,
                                    config['memory_max_bytes'])
                publish(cgroup=str(group.path))
            libc = ctypes.CDLL(None, use_errno=True)
            if libc.prctl(36, 1, 0, 0, 0) != 0:
                raise OSError(ctypes.get_errno(), 'Cannot enable child subreaper')
            signal.signal(signal.SIGTERM, request_stop)
            signal.signal(signal.SIGINT, request_stop)
            os.sched_setaffinity(0, config.get('monitor_cpus', sorted(os.sched_getaffinity(0))))
            monotonic_deadline = time.monotonic() + max(0, deadline-time.time())
            command = [sys.executable, str(Path(__file__).with_name('termination_parallel_resources.py')),
                       '--exec', json.dumps(spec['cpus']), str(group.path) if group else '-',
                       *spec['command']]
            with (directory/'logs/cli.stdout').open('a') as out, (directory/'logs/cli.stderr').open('a') as err:
                out_start, err_start = out.tell(), err.tell()
                if time.time() >= deadline or stopped or (run/'stop.request').exists():
                    publish(state='deadline_reached' if time.time() >= deadline else 'stopped')
                    return 1
                # Inherit the allocation at fork, before the bootstrap can be
                # sampled. Setting it only inside the bootstrap has a race.
                monitor_cpus = os.sched_getaffinity(0)
                os.sched_setaffinity(0, spec['cpus'])
                try:
                    child = subprocess.Popen(command, cwd=spec['cwd'], env=spec['environment'],
                                             stdin=subprocess.DEVNULL, stdout=out, stderr=err,
                                             start_new_session=True)
                finally:
                    os.sched_setaffinity(0, monitor_cpus)
                publish(state='running', cli_pid=child.pid, cli_start_ticks=live_identity(child.pid),
                        started_at=stamp(), cpus=spec['cpus'])
                peak, cpu_ticks, seen_ticks = 0, 0, {}
                reason, terminal = None, None
                while True:
                    # Poll first so exited CLI children can be reaped without losing status.
                    code = child.poll()
                    owned = descendants(os.getpid())
                    sample = sample_processes(owned)
                    peak = max(peak, sample['rss_bytes'])
                    for key, ticks in sample['cpu_ticks'].items():
                        cpu_ticks += max(0, ticks-seen_ticks.get(key, 0))
                    seen_ticks = sample['cpu_ticks']
                    resource = dict(rss_sum_bytes=sample['rss_bytes'], sampled_rss_peak_bytes=peak,
                                    sampled_cpu_seconds=cpu_ticks/os.sysconf('SC_CLK_TCK'),
                                    live_processes=len(sample['pids']))
                    if group:
                        resource.update(group.sample())
                    system_reason=None
                    if config['memory_mode']=='system_watchdog':
                        resource['system_memory']=system_memory_snapshot()
                        system_reason=memory_guard_reason(resource['system_memory'],config['memory_guard'])
                    if time.time() >= deadline or time.monotonic() >= monotonic_deadline:
                        terminal, reason = 'deadline_reached', 'absolute deadline'
                    elif stopped or (run/'stop.request').exists() or (directory/'stop.request').exists():
                        terminal, reason = 'stopped', 'stop requested'
                    elif group and group.oom_happened(resource):
                        terminal, reason = 'resource_limited', 'cgroup OOM event'
                    elif system_reason:
                        terminal, reason = 'resource_limited', system_reason
                    elif config['memory_mode']=='sampled_watchdog' and sample['rss_bytes'] >= config['memory_max_bytes']:
                        terminal, reason = 'resource_limited', 'sampled RSS threshold (not a hard limit)'
                    elif any(not set(mask) <= set(spec['cpus']) for mask in sample['affinities'].values()):
                        terminal, reason = 'interrupted', 'descendant CPU affinity escaped allocation'
                    publish(resources=resource)
                    reap_orphans({child.pid})
                    if terminal or code is not None:
                        break
                    time.sleep(poll)
                stop_children()
                if group:
                    group.kill()
                code = child.wait()
                reap_orphans(set())
                rows = read_rows(directory/'results.tsv')
                expected = {(s, tool) for s in config['symbols']}
                actual = {(r['symbol'], r['tool']) for r in rows}
                if not actual <= expected:
                    raise ValueError('Foreign result row')
                fatal = []
                for filename, offset in (('cli.stdout', out_start), ('cli.stderr', err_start)):
                    with (directory/'logs'/filename).open() as stream:
                        stream.seek(offset)
                        fatal.extend(line.strip() for line in stream
                                     if line.startswith(('ERROR:', 'error:', 'Fatal error:')))
                if terminal is None:
                    terminal = 'complete' if actual == expected and code in (0, 1) and not fatal else 'interrupted'
                    reason = '\n'.join(fatal) or (None if terminal == 'complete' else f'CLI exit {code}; incomplete results')
                publish(state=terminal, reason=reason, exit_code=code, completed=len(rows),
                        finished_at=stamp(), cleanup_complete=True)
                return 0 if terminal == 'complete' else 1
        except Exception as error:
            if child is not None:
                stop_children()
                if group:
                    group.kill()
                child.wait()
                reap_orphans(set())
            publish(state='blocked_resource_setup' if isinstance(error, PermissionError) else 'interrupted',
                    reason=str(error))
            return 1


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('run_dir', type=Path)
    parser.add_argument('tool')
    args = parser.parse_args()
    raise SystemExit(run_worker(args.run_dir, args.tool))
