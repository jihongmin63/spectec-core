#!/usr/bin/env python3
"""Six independent queues; persist each measurement before starting the next."""
import argparse
import collections
import ctypes
import datetime
import fcntl
import hashlib
import json
import os
from pathlib import Path
import signal
import subprocess
import sys
import time

from termination_monitor import atomic_write, descendants, live_identity, read_rows, stamp, stop_children, verify_inputs
from termination_parallel_resources import memory_guard_reason, sample_processes, system_memory_snapshot

WORKER_FINAL_STATES = ('complete', 'stopped', 'deadline_reached', 'supervisor_lost')
VERDICTS = ('YES', 'NO', 'MAYBE', 'TIMEOUT', 'ERROR', 'DEGENERATE', 'RESOURCE_LIMIT', 'HARNESS_TIMEOUT')


def read_json(path, default=None):
    return json.loads(path.read_text()) if path.exists() else default


def write_json(path, value):
    atomic_write(path, json.dumps(value, ensure_ascii=False, indent=2)+'\n')


def fixed_config(root):
    config = read_json(root/'config.json')
    digest = hashlib.sha256(json.dumps(config, sort_keys=True).encode()).hexdigest()
    marker = root/'config.sha256'
    if marker.exists() and marker.read_text().strip() != digest:
        raise ValueError('Configuration changed; use a new run directory')
    if len(set(config['symbols'])) != len(config['symbols']):
        raise ValueError('Duplicate symbols')
    for tool in config['tools']:
        if not tool.replace('_', '').isalnum():
            raise ValueError('Unsafe tool name')
    verify_inputs(root)
    atomic_write(marker, digest+'\n')
    return config


def become_subreaper():
    if ctypes.CDLL(None, use_errno=True).prctl(36, 1, 0, 0, 0) != 0:
        raise RuntimeError('Cannot supervise orphan solver descendants')


def reap():
    while True:
        try:
            if os.waitpid(-1, os.WNOHANG)[0] == 0:
                break
        except ChildProcessError:
            break


def job_command(template, symbol, attempt):
    command = []
    i = 0
    while i < len(template):
        arg = template[i]
        if arg in ('--out', '--proof-dir'):
            i += 2
        elif arg == '--all':
            command += ['--symbol', symbol]
            i += 1
        else:
            command.append(arg)
            i += 1
    return command + ['--out', str(attempt/'raw.tsv'), '--proof-dir', str(attempt/'proofs')]


def pressure(config):
    memory = system_memory_snapshot()
    return memory_guard_reason(memory, config['memory_guard']), memory


def worker(root, tool, parent_pid=None):
    config = read_json(root/'config.json')
    directory = root/'tools'/tool
    directory.mkdir(parents=True, exist_ok=True)
    with (directory/'worker.lock').open('a') as lock:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        # Parent verifies the immutable manifest once, before any worker launches.
        become_subreaper()
        spec = config['tools'][tool]
        os.sched_setaffinity(0, spec['cpus'])
        stopped = False
        child = None
        state = dict(tool=tool, pid=os.getpid(), start_ticks=live_identity(os.getpid()),
                     state='starting', symbol=None, job_id=None, rss_bytes=0)

        def publish(**fields):
            state.update(fields, updated_at=stamp())
            write_json(directory/'state.json', state)

        def stop(*_):
            nonlocal stopped
            stopped = True

        def stop_reason():
            if parent_pid is not None and os.getppid() != parent_pid:
                return 'supervisor_lost'
            if time.time() >= config['deadline_epoch']:
                return 'deadline_reached'
            if stopped or (root/'stop.request').exists():
                return 'stopped'
            return None

        signal.signal(signal.SIGTERM, stop)
        signal.signal(signal.SIGINT, stop)
        try:
            for index, symbol in enumerate(config['symbols']):
                job = directory/'jobs'/f'{index:04d}'
                result_file = job/'result.json'
                if result_file.exists():
                    previous = read_json(result_file)
                    if (previous['symbol'], previous['tool']) != (symbol, tool):
                        raise ValueError('Foreign result')
                    continue
                while True:
                    reason = stop_reason()
                    if reason:
                        publish(state=reason, symbol=None, job_id=None, rss_bytes=0)
                        return 1
                    why, memory = pressure(config)
                    if not why:
                        break
                    publish(state='waiting_memory', symbol=None, job_id=None, reason=why, rss_bytes=0)
                    time.sleep(config['poll_seconds'])
                attempt = job/f'attempt-{time.time_ns()}'
                (attempt/'proofs').mkdir(parents=True)
                identity = attempt.name + f'-{index}'
                command = job_command(spec['command'], symbol, attempt)
                started = stamp()
                begin = time.monotonic()
                peak = 0
                terminal = None
                detail = None
                publish(state='starting_job', symbol=symbol, job_id=identity, started_at=started,
                        rss_bytes=0, reason=None)
                with (attempt/'stdout.log').open('w') as out, (attempt/'stderr.log').open('w') as err:
                    child = subprocess.Popen(command, cwd=spec.get('cwd', str(root)),
                                             env=spec['environment'], stdin=subprocess.DEVNULL,
                                             stdout=out, stderr=err, start_new_session=True)
                    while child.poll() is None:
                        reason = stop_reason()
                        if reason:
                            terminal, detail = reason, reason
                            break
                        cancel = read_json(directory/'cancel-current.json', {})
                        if cancel.get('job_id') == identity:
                            terminal, detail = 'RESOURCE_LIMIT', cancel
                            break
                        if time.monotonic()-begin >= config['job_wall_seconds']:
                            terminal, detail = 'HARNESS_TIMEOUT', 'CLI wall limit including preprocessing'
                            break
                        sampled = sample_processes(descendants(os.getpid()))
                        peak = max(peak, sampled['rss_bytes'])
                        publish(state='running', cli_pid=child.pid, rss_bytes=sampled['rss_bytes'],
                                peak_rss_bytes=peak, elapsed_seconds=time.monotonic()-begin)
                        time.sleep(config['poll_seconds'])
                    stop_children()
                    code = child.wait()
                    reap()
                elapsed = time.monotonic()-begin
                if terminal in ('stopped', 'deadline_reached', 'supervisor_lost'):
                    write_json(attempt/'interrupted.json', dict(reason=terminal, finished_at=stamp()))
                    publish(state=terminal, symbol=None, job_id=None, rss_bytes=0)
                    return 1
                result = dict(symbol=symbol, tool=tool, verdict=terminal, stats='-', seconds=None,
                              detail=detail, wall_seconds=elapsed, peak_rss_bytes=peak,
                              started_at=started, finished_at=stamp(), exit_code=code,
                              attempt=str(attempt.relative_to(root)))
                if terminal is None:
                    try:
                        rows = read_rows(attempt/'raw.tsv')
                        if code not in (0, 1) or len(rows) != 1 or (rows[0]['symbol'], rows[0]['tool']) != (symbol, tool):
                            raise ValueError(f'CLI exit {code}; expected one result for {symbol}/{tool}')
                        result.update(rows[0])
                    except Exception as error:
                        result.update(verdict='ERROR', detail=str(error))
                write_json(result_file, result)
                publish(state='between_jobs', symbol=None, job_id=None, rss_bytes=0,
                        last_result_at=result['finished_at'], last_result=result)
            publish(state='complete', symbol=None, job_id=None, rss_bytes=0)
            return 0
        except Exception as error:
            publish(state='interrupted', reason=repr(error))
            raise
        finally:
            stop_children()
            if child is not None:
                child.wait()
            reap()


def collect(root, config, state, reason=None):
    per_tool = {}
    rows = []
    states = {}
    for tool in config['tools']:
        states[tool] = read_json(root/'tools'/tool/'state.json', {'state': 'pending'})
        found = [read_json(f) for f in sorted((root/'tools'/tool/'jobs').glob('*/result.json'))]
        if len({r['symbol'] for r in found}) != len(found):
            raise ValueError('Duplicate result')
        for r in found:
            if r['symbol'] not in config['symbols'] or r['tool'] != tool or r['verdict'] not in VERDICTS:
                raise ValueError('Foreign or invalid result')
        counts = dict.fromkeys(VERDICTS, 0)
        for r in found:
            counts[r['verdict']] += 1
        counts.update(completed=len(found), remaining=len(config['symbols'])-len(found),
                      state=states[tool]['state'], symbol=states[tool].get('symbol'),
                      solver_seconds=sum(r['seconds'] or 0 for r in found),
                      wall_seconds=sum(r['wall_seconds'] for r in found))
        per_tool[tool] = counts
        rows += found
    total = len(config['symbols'])*len(config['tools'])
    kinds = {}
    for kind in ('relations', 'functions'):
        wanted = [s for s in config['symbols'] if s.startswith('$') == (kind == 'functions')]
        kinds[kind] = dict(total=len(wanted)*len(config['tools']),
                           completed=sum(r['symbol'] in wanted for r in rows))
    summary = dict(state=state, reason=reason, updated_at=stamp(), completed=len(rows), total=total,
                   remaining=total-len(rows), per_tool=per_tool, workers=states, categories=kinds,
                   last_result_at=max((r['finished_at'] for r in rows), default=None),
                   deadline_at=datetime.datetime.fromtimestamp(config['deadline_epoch'],datetime.timezone(datetime.timedelta(hours=9))).isoformat(),
                   timeout_seconds=config['timeout_seconds'], supervisor_pid=os.getpid())
    write_json(root/'progress.json', summary)
    columns = ['tool','state','completed','remaining',*VERDICTS,'symbol']
    table = ['\t'.join(columns)]
    for tool,c in per_tool.items():
        table.append('\t'.join([tool]+[str(c[k]) for k in columns[1:]]))
    atomic_write(root/'summary.tsv', '\n'.join(table)+'\n')
    result_columns = ['symbol','tool','verdict','seconds','wall_seconds','peak_rss_bytes','finished_at']
    atomic_write(root/'results.tsv', '\n'.join(['\t'.join(result_columns)]+[
        '\t'.join(str(r.get(k, '')) for k in result_columns) for r in rows])+'\n')
    text = ['P4 종료성 30분 전수 측정', f"갱신: {summary['updated_at']}", f'상태: {state}',
            f"결과 기록: {len(rows)} / {total}", f"마지막 결과: {summary['last_result_at']}",
            f"마감: {summary['deadline_at']}", 'solver 제한: 1800초; 전처리 포함 외부 제한: 2400초',
            f"relation: {kinds['relations']['completed']} / {kinds['relations']['total']}",
            f"function: {kinds['functions']['completed']} / {kinds['functions']['total']}",
            'RESOURCE_LIMIT: 전체 메모리 여유 부족으로 해당 검사 중단; 도구의 판정이 아님.',
            'TIMEOUT/MAYBE는 미증명. RSS는 표본 합이며 공유 페이지 중복 가능.',
            '원본: tools/<tool>/jobs/<index>/result.json 및 attempt-*/raw.tsv, 로그, proofs.', '', *table]
    if reason:
        text.append(str(reason))
    atomic_write(root/'STATUS.txt', '\n'.join(text)+'\n')
    return summary


def kill_orphans(workers):
    # Solver sessions of a worker that died abruptly are reparented to this
    # subreaper; they must go before the job is retried.
    keep = set()
    for pid in workers:
        keep |= {pid, *descendants(pid)}
    end = time.monotonic()+120
    while time.monotonic() < end:
        orphans = {p:i for p,i in descendants(os.getpid()).items() if p not in keep}
        if not orphans:
            return
        for pid, identity in orphans.items():
            if live_identity(pid) == identity:
                try:
                    os.kill(pid, signal.SIGKILL)
                except ProcessLookupError:
                    pass
        time.sleep(.5)
        reap()
    raise RuntimeError('Orphaned solver processes could not be stopped')


def choose_victim(states):
    candidates = [(s.get('rss_bytes', 0), tool, s) for tool,s in states.items()
                  if s.get('state') == 'running' and s.get('job_id')]
    return max(candidates, default=None, key=lambda item: item[0])


def supervise(root):
    with (root/'supervisor.lock').open('a') as lock:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        config = fixed_config(root)
        os.sched_setaffinity(0, config['monitor_cpus'])
        become_subreaper()
        stopped = False
        processes = {}
        streams = []

        def stop(*_):
            nonlocal stopped
            stopped = True

        signal.signal(signal.SIGTERM, stop)
        signal.signal(signal.SIGINT, stop)
        if time.time() >= config['deadline_epoch'] or (root/'stop.request').exists():
            collect(root, config, 'deadline_reached' if time.time() >= config['deadline_epoch'] else 'stopped')
            return 1
        for tool in config['tools']:
            old = read_json(root/'tools'/tool/'state.json', {})
            if old.get('pid') and live_identity(old['pid']) == old.get('start_ticks'):
                raise RuntimeError('Previous worker still alive: '+tool)
        terminal = None
        reason = None
        pending_cancel = None
        published = 0
        crashes = {}
        restart_at = {}
        abandoned = []
        max_restarts = config.get('max_worker_restarts', 3)
        delay = config.get('restart_delay_seconds', 30)

        def completed(tool):
            return len(list((root/'tools'/tool/'jobs').glob('*/result.json')))

        def spawn(tool):
            directory = root/'tools'/tool
            directory.mkdir(parents=True, exist_ok=True)
            log = (directory/'worker.log').open('a')
            streams.append(log)
            processes[tool] = subprocess.Popen([sys.executable, '-B', str(Path(__file__).resolve()),
                                                str(root), '--worker', tool, '--parent-pid', str(os.getpid())],
                                               stdout=log, stderr=log, stdin=subprocess.DEVNULL,
                                               start_new_session=True)

        def worker_event(**event):
            with (root/'worker-events.jsonl').open('a') as log:
                log.write(json.dumps(dict(at=stamp(), **event), ensure_ascii=False)+'\n');log.flush()

        try:
            for tool in config['tools']:
                spawn(tool)
            while True:
                codes = {t:p.poll() for t,p in processes.items()}
                states = {t:read_json(root/'tools'/t/'state.json', {}) for t in processes}
                if stopped or (root/'stop.request').exists():
                    terminal,reason = 'stopped','stop requested'
                elif time.time() >= config['deadline_epoch']:
                    terminal,reason = 'deadline_reached','absolute deadline'
                for tool,code in codes.items():
                    if terminal or code in (None, 0) or tool in restart_at or tool in abandoned:
                        continue
                    if states[tool].get('state') in WORKER_FINAL_STATES:
                        continue
                    kill_orphans([p.pid for p in processes.values() if p.poll() is None])
                    done = completed(tool)
                    count = crashes.get(tool, (0, done))
                    count = (count[0]+1, done) if count[1] == done else (1, done)
                    crashes[tool] = count
                    event = dict(tool=tool, exit_code=code, worker_state=states[tool].get('state'),
                                 symbol=states[tool].get('symbol'), reason=states[tool].get('reason'),
                                 consecutive_crashes=count[0])
                    if count[0] > max_restarts:
                        abandoned.append(tool)
                        worker_event(action='abandon', **event)
                    else:
                        restart_at[tool] = time.monotonic()+delay
                        worker_event(action='restart', **event)
                for tool,when in list(restart_at.items()):
                    if not terminal and time.monotonic() >= when:
                        del restart_at[tool]
                        spawn(tool)
                        codes[tool] = None
                why,memory = pressure(config)
                if pending_cancel:
                    tool,identity = pending_cancel
                    if states[tool].get('job_id') != identity or codes[tool] is not None:
                        pending_cancel = None
                if why and not terminal and not pending_cancel:
                    victim = choose_victim({t:s for t,s in states.items() if codes[t] is None})
                    if victim:
                        _,tool,s = victim
                        request = dict(job_id=s['job_id'],symbol=s['symbol'],reason=why,
                                       requested_at=stamp(),system_memory=memory,rss_bytes=s['rss_bytes'])
                        write_json(root/'tools'/tool/'cancel-current.json', request)
                        with (root/'resource-events.jsonl').open('a') as log:
                            log.write(json.dumps(dict(tool=tool,**request))+'\n');log.flush()
                        pending_cancel = tool,s['job_id']
                if terminal:
                    for p in processes.values():
                        if p.poll() is None:
                            p.terminate()
                    break
                if not restart_at and all(code is not None for code in codes.values()):
                    summary = collect(root,config,'complete')
                    terminal = 'complete' if summary['remaining']==0 else 'interrupted'
                    if abandoned:
                        reason = 'workers abandoned after repeated crashes: '+', '.join(abandoned)
                    elif terminal == 'interrupted':
                        reason = 'every worker exited with jobs remaining'
                    break
                if time.monotonic()-published >= config['publish_seconds']:
                    collect(root,config,'waiting_memory' if why else 'running',why)
                    published = time.monotonic()
                time.sleep(config['poll_seconds'])
        finally:
            for p in processes.values():
                if p.poll() is None:p.terminate()
            end = time.monotonic()+8
            while any(p.poll() is None for p in processes.values()) and time.monotonic()<end:
                time.sleep(.05)
            stop_children()
            for p in processes.values():p.wait()
            reap()
            for stream in streams:stream.close()
            collect(root,config,terminal or 'interrupted',reason)
        return 0 if terminal == 'complete' else 1


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('root', type=Path)
    parser.add_argument('--worker')
    parser.add_argument('--parent-pid', type=int)
    args = parser.parse_args()
    root = args.root.resolve()
    raise SystemExit(worker(root,args.worker,args.parent_pid) if args.worker else supervise(root))
