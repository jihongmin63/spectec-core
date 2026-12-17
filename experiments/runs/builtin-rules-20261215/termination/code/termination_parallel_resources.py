"""Resource validation and Linux process measurements for termination sweeps."""
import os
from pathlib import Path
import re
import time

from termination_monitor import live_identity


def topology_snapshot():
    topology = {}
    for cpu in sorted(os.sched_getaffinity(0)):
        base = Path(f'/sys/devices/system/cpu/cpu{cpu}')
        siblings = parse_cpu_list((base/'topology/thread_siblings_list').read_text())
        cache = next(p for p in (base/'cache').glob('index*')
                     if (p/'level').read_text().strip() == '3')
        topology[str(cpu)] = dict(siblings=siblings, l3=(cache/'id').read_text().strip())
    return topology


def parse_cpu_list(text):
    cpus = set()
    for part in text.strip().split(','):
        if not part:
            continue
        bounds = list(map(int, part.split('-')))
        cpus.update(range(bounds[0], bounds[-1] + 1))
    return sorted(cpus)


def capabilities(cgroup_root=None):
    base = Path(cgroup_root or '/sys/fs/cgroup')
    control = base/'cgroup.subtree_control'
    memory_max = Path('/sys/fs/cgroup/memory.max').read_text().strip()
    return dict(allowed_cpus=sorted(os.sched_getaffinity(0)),
                cgroup_writable=base.exists() and os.access(base, os.W_OK),
                memory_available=control.exists() and 'memory' in control.read_text().split(),
                parent_memory_max_bytes=None if memory_max == 'max' else int(memory_max))


def validate_resources(config, topology, capabilities, *, now=None):
    now = time.time() if now is None else now
    if config['deadline_epoch'] <= now:
        raise ValueError('Global deadline has already passed')
    if config['topology'] != topology:
        raise ValueError('CPU topology changed; use a new run configuration')
    mode = config['memory_mode']
    if mode not in ('cgroup', 'sampled_watchdog', 'system_watchdog'):
        raise ValueError('Unknown memory isolation mode')
    if mode == 'cgroup' and not (capabilities['cgroup_writable']
                                and capabilities['memory_available']):
        raise PermissionError('A writable delegated cgroup with memory enabled is required')
    limit = config['memory_max_bytes']
    if mode != 'system_watchdog' and (not isinstance(limit, int) or limit <= 0):
        raise ValueError('Memory limit must be a positive integer')
    if mode == 'system_watchdog':
        if limit is not None:
            raise ValueError('System watchdog must not impose a per-tool memory limit')
        policy = config['memory_guard']
        if any(not isinstance(policy[k], int) or policy[k] <= 0
               for k in ('cgroup_reserve_bytes', 'host_reserve_bytes')):
            raise ValueError('Memory reserve must be positive')
    tools = config['tools']
    if not tools:
        raise ValueError('No tools configured')
    maximum = capabilities['parent_memory_max_bytes']
    if maximum is not None and limit is not None and len(tools)*limit >= maximum:
        raise ValueError('Tool budgets leave no memory for the supervisor or other work')
    used, widths, cpu_sets = set(), set(), {}
    for name, spec in tools.items():
        cpus = set(spec['cpus'])
        if len(cpus) != len(spec['cpus']) or not cpus:
            raise ValueError('Empty or duplicate CPU assignment: ' + name)
        if used & cpus or not cpus <= set(capabilities['allowed_cpus']):
            raise ValueError('Overlapping or unavailable CPUs: ' + name)
        for cpu in cpus:
            if not set(topology[str(cpu)]['siblings']) <= cpus:
                raise ValueError('SMT siblings split between workers: ' + name)
        if len({topology[str(cpu)]['l3'] for cpu in cpus}) != 1:
            raise ValueError('A worker spans L3 groups: ' + name)
        used |= cpus
        widths.add(len(cpus))
        cpu_sets[name] = sorted(cpus)
    if len(widths) != 1:
        raise ValueError('Workers must have equal CPU allocations')
    return dict(cpu_sets=cpu_sets, memory_mode=mode, memory_max_bytes=limit,
                deadline_epoch=config['deadline_epoch'])


def system_memory_snapshot():
    base=Path('/sys/fs/cgroup')
    maximum=(base/'memory.max').read_text().strip()
    stats={k:int(v) for k,v in (line.split() for line in (base/'memory.stat').read_text().splitlines())}
    available=next(int(line.split()[1])*1024 for line in Path('/proc/meminfo').read_text().splitlines()
                   if line.startswith('MemAvailable:'))
    return dict(cgroup_max_bytes=None if maximum=='max' else int(maximum),
                cgroup_current_bytes=int((base/'memory.current').read_text()),
                inactive_file_bytes=stats.get('inactive_file',0),
                slab_reclaimable_bytes=stats.get('slab_reclaimable',0),
                host_available_bytes=available)


def memory_headroom(memory, policy):
    """Bytes that can still be committed before memory_guard_reason fires."""
    room = memory['host_available_bytes'] - policy['host_reserve_bytes']
    if memory['cgroup_max_bytes'] is not None:
        working = max(0, memory['cgroup_current_bytes'] - memory['inactive_file_bytes']
                      - memory['slab_reclaimable_bytes'])
        room = min(room, memory['cgroup_max_bytes'] - working - policy['cgroup_reserve_bytes'])
    return room


def memory_guard_reason(memory, policy):
    if memory['host_available_bytes'] < policy['host_reserve_bytes']:
        return 'host available memory below reserve'
    maximum=memory['cgroup_max_bytes']
    if maximum is not None:
        # Approximation: inactive file cache and reclaimable slab are not
        # anonymous working memory. Reclaim is not instantaneous or guaranteed.
        working=max(0,memory['cgroup_current_bytes']-memory['inactive_file_bytes']
                    -memory['slab_reclaimable_bytes'])
        if maximum-working < policy['cgroup_reserve_bytes']:
            return 'estimated cgroup memory headroom below reserve'
    return None


def sample_processes(identities):
    """RSS sum is sampled, may double-count shared pages, and is not a hard cap."""
    rss, ticks, pids, affinities = 0, {}, [], {}
    for pid, start in identities.items():
        try:
            fields = Path(f'/proc/{pid}/stat').read_text().rsplit(')', 1)[1].split()
            if fields[0] == 'Z' or fields[19] != start:
                continue
            rss += int(fields[21]) * os.sysconf('SC_PAGE_SIZE')
            ticks[f'{pid}:{start}'] = int(fields[11]) + int(fields[12])
            pids.append(pid)
            for task in Path(f'/proc/{pid}/task').iterdir():
                try:
                    affinities[int(task.name)] = sorted(os.sched_getaffinity(int(task.name)))
                except ProcessLookupError:
                    pass
        except (FileNotFoundError, ProcessLookupError):
            pass
    return dict(rss_bytes=rss, cpu_ticks=ticks, pids=sorted(pids), affinities=affinities)


class MemoryGroup:
    """An owned leaf below a pre-delegated, memory-enabled cgroup."""
    def __init__(self, root, run_name, tool, limit):
        if not all(re.fullmatch(r'[A-Za-z0-9_.-]+', s) for s in (run_name, tool)):
            raise ValueError('Unsafe cgroup name')
        self.path = Path(root).resolve() / ('spectec-' + run_name + '-' + tool)
        self.path.mkdir(exist_ok=True)
        if (self.path/'cgroup.procs').read_text().strip():
            raise RuntimeError('Refusing to reuse a populated cgroup')
        for name, value in (('memory.max', limit), ('memory.swap.max', 0),
                            ('memory.oom.group', 1), ('memory.high', 'max')):
            (self.path/name).write_text(str(value))
        self.initial_events = self.sample()['memory_events']

    def sample(self):
        def pairs(name):
            return {k: int(v) for k, v in
                    (line.split() for line in (self.path/name).read_text().splitlines())}
        peak = self.path/'memory.peak'
        return dict(memory_current_bytes=int((self.path/'memory.current').read_text()),
                    memory_peak_bytes=int(peak.read_text()) if peak.exists() else None,
                    memory_events=pairs('memory.events'),
                    cpu_seconds=pairs('cpu.stat')['usage_usec']/1_000_000)

    def oom_happened(self, sample):
        return any(sample['memory_events'].get(k, 0) > self.initial_events.get(k, 0)
                   for k in ('oom', 'oom_kill', 'oom_group_kill'))

    def kill(self):
        if (self.path/'cgroup.procs').read_text().strip():
            (self.path/'cgroup.kill').write_text('1')
        for _ in range(50):
            if not (self.path/'cgroup.procs').read_text().strip():
                return
            time.sleep(.02)
        raise RuntimeError('cgroup remained populated after kill')


if __name__ == '__main__':
    import json
    import sys
    # The bootstrap joins the group before executing any prover/CLI code.
    if len(sys.argv) < 5 or sys.argv[1] != '--exec':
        raise SystemExit('usage: resources.py --exec CPUS_JSON CGROUP_OR_DASH COMMAND...')
    os.sched_setaffinity(0, json.loads(sys.argv[2]))
    if sys.argv[3] != '-':
        (Path(sys.argv[3])/'cgroup.procs').write_text(str(os.getpid()))
    os.execvpe(sys.argv[4], sys.argv[4:], os.environ)
