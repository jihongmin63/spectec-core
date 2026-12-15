#!/usr/bin/env python3
"""Run (tool, symbol) jobs on equal CPU slots, admitting each by its expected memory.

Every job is measured by its own short-lived process pinned to one slot, and its
result is persisted before the slot takes another job.  A job whose result was
set aside (``superseded-*.json``) is a rerun; reruns wait behind the remaining
jobs.  Relations precede functions, as in the original per-tool queues.  When the
memory guard fires, a recently started job that frees enough is preempted and
requeued; only the largest job's cancellation counts as RESOURCE_LIMIT.
"""
import argparse
import bisect
import collections
import ctypes
import datetime
import fcntl
import hashlib
import itertools
import json
import math
import os
from pathlib import Path
import random
import signal
import subprocess
import sys
import time

from termination_monitor import atomic_write, descendants, live_identity, read_rows, stamp, stop_children, verify_inputs
from termination_parallel_resources import memory_guard_reason, memory_headroom, sample_processes, system_memory_snapshot

INTERRUPTED = ('stopped', 'deadline_reached', 'supervisor_lost')
VERDICTS = ('YES', 'NO', 'MAYBE', 'TIMEOUT', 'ERROR', 'DEGENERATE', 'RESOURCE_LIMIT', 'HARNESS_TIMEOUT')
RESOURCE_EXIT = 3
GIB = 2**30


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
    slots = config['slots']
    if not slots or any(not cpus for cpus in slots) or len({len(cpus) for cpus in slots}) != 1:
        raise ValueError('Slots must be non-empty CPU sets of equal width')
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


def job_dir(root, tool, index):
    return root/'tools'/tool/'jobs'/f'{index:04d}'


def slot_dir(root, slot):
    return root/'slots'/str(slot)


def pressure(config):
    memory = system_memory_snapshot()
    return memory_guard_reason(memory, config['memory_guard']), memory


def run_job(root, tool, index, slot, parent_pid=None):
    """Measure one job on one slot; exit RESOURCE_EXIT when cancelled for memory."""
    config = read_json(root/'config.json')
    symbol = config['symbols'][index]
    spec = config['tools'][tool]
    cpus = config['slots'][slot]
    job = job_dir(root, tool, index)
    job.mkdir(parents=True, exist_ok=True)
    slot_dir(root, slot).mkdir(parents=True, exist_ok=True)
    with (job/'job.lock').open('a') as lock:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        if (job/'result.json').exists():
            return 0
        become_subreaper()
        os.sched_setaffinity(0, cpus)
        stopped = False
        child = None
        attempt = job/f'attempt-{time.time_ns()}'
        identity = f'{attempt.name}-{index}'
        state = dict(slot=slot, cpus=cpus, pid=os.getpid(), start_ticks=live_identity(os.getpid()),
                     tool=tool, index=index, symbol=symbol, job_id=identity, state='starting_job',
                     rss_bytes=0)

        def publish(**fields):
            state.update(fields, updated_at=stamp())
            write_json(slot_dir(root, slot)/'state.json', state)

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
            (attempt/'proofs').mkdir(parents=True)
            reason = stop_reason()
            if reason:
                write_json(attempt/'interrupted.json', dict(reason=reason, finished_at=stamp()))
                publish(state=reason)
                return 1
            command = job_command(spec['command'], symbol, attempt)
            started = stamp()
            begin = time.monotonic()
            peak = 0
            terminal = None
            detail = None
            publish(started_at=started)
            with (attempt/'stdout.log').open('w') as out, (attempt/'stderr.log').open('w') as err:
                child = subprocess.Popen(command, cwd=spec.get('cwd', str(root)),
                                         env=spec['environment'], stdin=subprocess.DEVNULL,
                                         stdout=out, stderr=err, start_new_session=True)
                while child.poll() is None:
                    reason = stop_reason()
                    if reason:
                        terminal, detail = reason, reason
                        break
                    cancel = read_json(slot_dir(root, slot)/'cancel-current.json', {})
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
                    rss_limit = config.get('job_rss_limit_bytes')
                    if rss_limit is not None and sampled['rss_bytes'] > rss_limit:
                        terminal = 'RESOURCE_LIMIT'
                        detail = dict(job_id=identity, tool=tool, symbol=symbol,
                                      reason='per-job RSS limit exceeded',
                                      preempted=False, per_job_limit=True,
                                      limit_bytes=rss_limit, rss_bytes=sampled['rss_bytes'],
                                      requested_at=stamp())
                        break
                    time.sleep(config['poll_seconds'])
                stop_children()
                code = child.wait()
                reap()
            elapsed = time.monotonic()-begin
            if terminal in INTERRUPTED:
                write_json(attempt/'interrupted.json', dict(reason=terminal, finished_at=stamp()))
                publish(state=terminal, rss_bytes=0)
                return 1
            result = dict(symbol=symbol, tool=tool, verdict=terminal, stats='-', seconds=None,
                          detail=detail, wall_seconds=elapsed, peak_rss_bytes=peak,
                          started_at=started, finished_at=stamp(), exit_code=code,
                          attempt=str(attempt.relative_to(root)), slot=slot, cpus=cpus)
            if terminal == 'RESOURCE_LIMIT':
                write_json(attempt/'resource-limit.json', result)
                publish(state='resource_limit', rss_bytes=0)
                return RESOURCE_EXIT
            if terminal is None:
                try:
                    rows = read_rows(attempt/'raw.tsv')
                    if code not in (0, 1) or len(rows) != 1 or (rows[0]['symbol'], rows[0]['tool']) != (symbol, tool):
                        raise ValueError(f'CLI exit {code}; expected one result for {symbol}/{tool}')
                    result.update(rows[0])
                except Exception as error:
                    result.update(verdict='ERROR', detail=str(error))
            write_json(job/'result.json', result)
            publish(state='finished', rss_bytes=0, last_result=result)
            return 0
        except Exception as error:
            publish(state='interrupted', reason=repr(error))
            raise
        finally:
            stop_children()
            if child is not None:
                child.wait()
            reap()


def symbol_sizes(root, config):
    sizes = {symbol: int(size) for symbol, size in
             (line.split('\t') for line in (root/'symbols.tsv').read_text().splitlines() if line)}
    missing = [s for s in config['symbols'] if s not in sizes]
    if missing:
        raise ValueError('Symbols without a size: '+', '.join(missing[:5]))
    return sizes


def kind_of(symbol):
    return 'function' if symbol.startswith('$') else 'relation'


def group_key(policy, sizes, tool, symbol):
    buckets = policy['size_buckets']
    return tool, kind_of(symbol), buckets[bisect.bisect_right(buckets, sizes[symbol])-1]


def peak_samples(root, config, sizes):
    """Measured peaks by (tool, kind, size bucket). A cancelled run's peak is only a lower bound."""
    groups = collections.defaultdict(list)
    for tool in config['tools']:
        for path in (root/'tools'/tool/'jobs').glob('*/result.json'):
            result = read_json(path)
            if result['verdict'] != 'RESOURCE_LIMIT':
                groups[group_key(config['memory_estimate'], sizes, tool, result['symbol'])].append(result['peak_rss_bytes'])
    return {key: sorted(values) for key, values in groups.items()}


def prior_peak(job):
    """Largest peak an earlier, set-aside or cancelled attempt of this job reached."""
    records = [*job.glob('superseded-*.json'), *job.glob('attempt-*/resource-limit.json')]
    return max((read_json(path)['peak_rss_bytes'] for path in records), default=0)


def estimate(policy, samples, key, prior):
    """Expected peak RSS of one job. Borrowed evidence is capped; the job's own is not."""
    tool, kind, bucket = key

    def quantile(values):
        return values[min(len(values)-1, int(policy['quantile']*len(values)))]

    own = samples.get(key, [])
    if len(own) >= policy['min_samples']:
        expected = quantile(own)
    else:
        other = 'relation' if kind == 'function' else 'function'
        borrowed = samples.get((tool, other, bucket), [])
        if len(borrowed) < policy['min_samples']:
            borrowed = sorted(v for k, values in samples.items() if k[0] == tool for v in values)
        expected = min(quantile(borrowed) if borrowed else policy['default_bytes'],
                       policy['fallback_cap_bytes'])
    return max(expected, int(policy['rerun_factor']*prior))


def build_queues(root, config, sizes):
    """Reruns by ascending prior peak; remaining relations largest first, then shuffled functions."""
    reruns, relations, functions = [], collections.defaultdict(list), collections.defaultdict(list)
    for tool in config['tools']:
        for index, symbol in enumerate(config['symbols']):
            job = job_dir(root, tool, index)
            if (job/'result.json').exists():
                continue
            if any(job.glob('superseded-*.json')):
                reruns.append((prior_peak(job), tool, index))
            elif kind_of(symbol) == 'relation':
                relations[tool].append(index)
            else:
                functions[tool].append(index)
    shuffle = random.Random(config['queue_seed'])
    for tool in config['tools']:
        relations[tool].sort(key=lambda i: -sizes[config['symbols'][i]])
        shuffle.shuffle(functions[tool])

    def interleave(per_tool):
        lanes = [[(tool, i) for i in per_tool[tool]] for tool in config['tools']]
        return [job for group in itertools.zip_longest(*lanes) for job in group if job]

    return [(tool, index) for _, tool, index in sorted(reruns)], interleave(relations)+interleave(functions)


def choose(candidates, expected, free, idle, busy, caps):
    """First candidate within its tool's slot cap whose expected peak fits;
    with every slot idle, the first such candidate regardless of memory."""
    allowed = [job for job in candidates if busy[job[0]] < caps.get(job[0], math.inf)]
    for job in allowed:
        if expected(job) <= free:
            return job
    return allowed[0] if idle and allowed else None


def choose_victim(states, deficit):
    """The most recently started job whose RSS covers the deficit; else the largest.

    A job cancelled to make room for a larger one is preempted, not resource
    limited: it is requeued without counting against its retries.
    """
    running = [(slot, s) for slot, s in states.items() if s.get('state') == 'running']
    if not running:
        return None
    largest = max(running, key=lambda item: item[1].get('rss_bytes', 0))
    covering = [item for item in running if item[1].get('rss_bytes', 0) >= deficit]
    victim = min(covering, key=lambda item: item[1].get('elapsed_seconds', 0)) if covering else largest
    return victim + (victim is not largest,)


def kill_orphans(jobs):
    # Solver sessions of a job process that died abruptly are reparented to this
    # subreaper; they must go before the job is retried.
    keep = set()
    for pid in jobs:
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


def collect(root, config, state, reason=None, running=(), queued=(0, 0), set_aside=()):
    per_tool = {}
    rows = []
    reruns = {tool: {int(p.parent.name) for p in (root/'tools'/tool/'jobs').glob('*/superseded-*.json')}
              for tool in config['tools']}
    busy = collections.defaultdict(list)
    for tool, symbol in running:
        busy[tool].append(symbol)
    for tool in config['tools']:
        found = [read_json(f) for f in sorted((root/'tools'/tool/'jobs').glob('*/result.json'))]
        if len({r['symbol'] for r in found}) != len(found):
            raise ValueError('Duplicate result')
        for r in found:
            if r['symbol'] not in config['symbols'] or r['tool'] != tool or r['verdict'] not in VERDICTS:
                raise ValueError('Foreign or invalid result')
        counts = dict.fromkeys(VERDICTS, 0)
        for r in found:
            counts[r['verdict']] += 1
        remaining = len(config['symbols'])-len(found)
        counts.update(completed=len(found), remaining=remaining,
                      state='complete' if not remaining else 'running' if busy[tool] else
                            'queued' if state in ('running', 'waiting_memory') else state,
                      symbol=','.join(busy[tool]) or None,
                      solver_seconds=sum(r['seconds'] or 0 for r in found),
                      wall_seconds=sum(r['wall_seconds'] for r in found))
        per_tool[tool] = counts
        rows += found
    total = len(config['symbols'])*len(config['tools'])
    index = {s: i for i, s in enumerate(config['symbols'])}
    rerun_total = sum(len(v) for v in reruns.values())
    rerun_done = sum(index[r['symbol']] in reruns[r['tool']] for r in rows)
    groups = dict(remaining=dict(total=total-rerun_total, completed=len(rows)-rerun_done),
                  reruns=dict(total=rerun_total, completed=rerun_done))
    kinds = {}
    for kind in ('relations', 'functions'):
        wanted = {s for s in config['symbols'] if kind_of(s)+'s' == kind}
        kinds[kind] = dict(total=len(wanted)*len(config['tools']),
                           completed=sum(r['symbol'] in wanted for r in rows))
    slots = {slot: read_json(slot_dir(root, slot)/'state.json', {'state': 'idle'})
             for slot in range(len(config['slots']))}
    summary = dict(state=state, reason=reason, updated_at=stamp(), completed=len(rows), total=total,
                   remaining=total-len(rows), per_tool=per_tool, slots=slots, categories=kinds,
                   groups=groups, queued=dict(reruns=queued[0], remaining=queued[1]),
                   set_aside=[dict(tool=t, symbol=config['symbols'][i], reason=why) for (t, i), why in set_aside],
                   last_result_at=max((r['finished_at'] for r in rows), default=None),
                   deadline_at=datetime.datetime.fromtimestamp(config['deadline_epoch'],datetime.timezone(datetime.timedelta(hours=9))).isoformat(),
                   timeout_seconds=config['timeout_seconds'], supervisor_pid=os.getpid())
    write_json(root/'progress.json', summary)
    columns = ['tool','state','completed','remaining',*VERDICTS,'symbol']
    table = ['\t'.join(columns)]
    for tool,c in per_tool.items():
        table.append('\t'.join([tool]+[str(c[k]) for k in columns[1:]]))
    atomic_write(root/'summary.tsv', '\n'.join(table)+'\n')
    result_columns = ['symbol','tool','verdict','seconds','wall_seconds','peak_rss_bytes','finished_at','slot']
    atomic_write(root/'results.tsv', '\n'.join(['\t'.join(result_columns)]+[
        '\t'.join(str(r.get(k, '')) for k in result_columns) for r in rows])+'\n')
    lines = []
    for slot, s in slots.items():
        busy_now = s.get('state') == 'running'
        lines.append(f"slot {slot} {config['slots'][slot]}: " +
                     (f"{s['tool']} {s['symbol']} {int(s.get('elapsed_seconds', 0))}s "
                      f"{s.get('rss_bytes', 0)/GIB:.1f}GiB" if busy_now else s.get('state', 'idle')))
    text = [config.get('status_title', 'P4 종료성 30분 전수 측정 (CPU 슬롯 공용 배치)'),
            f"갱신: {summary['updated_at']}", f'상태: {state}',
            f"결과 기록: {len(rows)} / {total}", f"마지막 결과: {summary['last_result_at']}",
            f"마감: {summary['deadline_at']}",
            config.get('status_limits', 'solver 제한: 1800초; 전처리 포함 외부 제한: 2400초'),
            f"남은 측정: {groups['remaining']['completed']} / {groups['remaining']['total']} (대기 {queued[1]})",
            f"재측정: {groups['reruns']['completed']} / {groups['reruns']['total']} (대기 {queued[0]})",
            f"relation: {kinds['relations']['completed']} / {kinds['relations']['total']}",
            f"function: {kinds['functions']['completed']} / {kinds['functions']['total']}",
            *lines,
            'RESOURCE_LIMIT: 가장 큰 작업으로서 메모리 감시에 걸려 재시도 후에도 중단된 검사; 도구의 판정이 아님.',
            'TIMEOUT/MAYBE는 미증명. RSS는 표본 합이며 공유 페이지 중복 가능.',
            '원본: tools/<tool>/jobs/<index>/result.json 및 attempt-*/raw.tsv, 로그, proofs.', '', *table]
    if set_aside:
        text.append('보류: '+', '.join(f"{t}/{config['symbols'][i]} ({why})" for (t, i), why in set_aside))
    if reason:
        text.append(str(reason))
    atomic_write(root/'STATUS.txt', '\n'.join(text)+'\n')
    return summary


def supervise(root):
    with (root/'supervisor.lock').open('a') as lock:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        config = fixed_config(root)
        os.sched_setaffinity(0, config['monitor_cpus'])
        become_subreaper()
        stopped = False

        def stop(*_):
            nonlocal stopped
            stopped = True

        signal.signal(signal.SIGTERM, stop)
        signal.signal(signal.SIGINT, stop)
        if time.time() >= config['deadline_epoch'] or (root/'stop.request').exists():
            collect(root, config, 'deadline_reached' if time.time() >= config['deadline_epoch'] else 'stopped')
            return 1
        for slot in range(len(config['slots'])):
            old = read_json(slot_dir(root, slot)/'state.json', {})
            if old.get('pid') and live_identity(old['pid']) == old.get('start_ticks'):
                raise RuntimeError(f'Previous job still alive in slot {slot}')
            slot_dir(root, slot).mkdir(parents=True, exist_ok=True)
        policy = config['memory_estimate']
        sizes = symbol_sizes(root, config)
        reruns, remaining = build_queues(root, config, sizes)
        is_rerun = set(reruns)
        samples, sampled_at, expectations = peak_samples(root, config, sizes), time.monotonic(), {}
        running = {}
        crashes = collections.Counter()
        set_aside = {}
        terminal = None
        reason = None
        pending_cancel = None
        published = 0

        def expected(job):
            if job not in expectations:
                tool, index = job
                expectations[job] = estimate(policy, samples, group_key(policy, sizes, tool, config['symbols'][index]),
                                             prior_peak(job_dir(root, tool, index)))
            return expectations[job]

        def requeue(job):
            expectations.pop(job, None)
            (reruns if job in is_rerun else remaining).insert(0, job)

        def event(**fields):
            with (root/'worker-events.jsonl').open('a') as log:
                log.write(json.dumps(dict(at=stamp(), **fields), ensure_ascii=False)+'\n')

        def spawn(slot, job):
            tool, index = job
            with (slot_dir(root, slot)/'worker.log').open('a') as log:
                return subprocess.Popen([sys.executable, '-B', str(Path(__file__).resolve()), str(root),
                                         '--job', tool, str(index), '--slot', str(slot),
                                         '--parent-pid', str(os.getpid())],
                                        stdout=log, stderr=log, stdin=subprocess.DEVNULL,
                                        start_new_session=True)

        def publish_state(state, why=None):
            collect(root, config, state, why,
                    running=[(t, config['symbols'][i]) for t, i in (r['job'] for r in running.values())],
                    queued=(len(reruns), len(remaining)), set_aside=list(set_aside.items()))

        try:
            while True:
                if stopped or (root/'stop.request').exists():
                    terminal, reason = 'stopped', 'stop requested'
                elif time.time() >= config['deadline_epoch']:
                    terminal, reason = 'deadline_reached', 'absolute deadline'
                if terminal:
                    break
                for slot, run in list(running.items()):
                    code = run['process'].poll()
                    if code is None:
                        continue
                    del running[slot]
                    tool, index = job = run['job']
                    directory = job_dir(root, tool, index)
                    if (directory/'result.json').exists():
                        continue
                    attempts = sorted(directory.glob('attempt-*'))
                    latest = attempts[-1] if attempts else None
                    if code == RESOURCE_EXIT and latest and (latest/'resource-limit.json').exists():
                        record = read_json(latest/'resource-limit.json')
                        limited = sum(not read_json(p)['detail'].get('preempted')
                                      for p in directory.glob('attempt-*/resource-limit.json'))
                        if record['detail'].get('per_job_limit') or limited > policy['resource_retries']:
                            write_json(directory/'result.json', record)
                        else:
                            event(action='requeue_after_preemption' if record['detail'].get('preempted')
                                  else 'requeue_after_resource_limit', tool=tool, symbol=record['symbol'],
                                  peak_rss_bytes=record['peak_rss_bytes'])
                            requeue(job)
                        continue
                    interrupted = read_json(latest/'interrupted.json', {}) if latest else {}
                    if interrupted.get('reason') == 'stopped':
                        set_aside[job] = 'stopped by operator'
                        event(action='hold', tool=tool, symbol=config['symbols'][index], exit_code=code)
                        continue
                    kill_orphans([r['process'].pid for r in running.values()])
                    crashes[job] += 1
                    if crashes[job] > config['max_job_restarts']:
                        set_aside[job] = 'repeated crashes'
                        event(action='abandon', tool=tool, symbol=config['symbols'][index], exit_code=code)
                    else:
                        event(action='restart', tool=tool, symbol=config['symbols'][index], exit_code=code,
                              consecutive_crashes=crashes[job])
                        requeue(job)
                why, memory = pressure(config)
                states = {slot: read_json(slot_dir(root, slot)/'state.json', {}) for slot in running}
                current = {slot: s for slot, s in states.items()
                           if (s.get('tool'), s.get('index')) == running[slot]['job']}
                if pending_cancel and current.get(pending_cancel[0], {}).get('job_id') != pending_cancel[1]:
                    pending_cancel = None
                if why and not pending_cancel:
                    deficit = max(0, -memory_headroom(memory, config['memory_guard'])) + policy['preempt_margin_bytes']
                    victim = choose_victim(current, deficit)
                    if victim:
                        slot, s, preempted = victim
                        request = dict(job_id=s['job_id'], tool=s['tool'], symbol=s['symbol'], reason=why,
                                       preempted=preempted, deficit_bytes=deficit,
                                       requested_at=stamp(), system_memory=memory, rss_bytes=s['rss_bytes'])
                        write_json(slot_dir(root, slot)/'cancel-current.json', request)
                        with (root/'resource-events.jsonl').open('a') as log:
                            log.write(json.dumps(dict(slot=slot, **request))+'\n')
                        pending_cancel = slot, s['job_id']
                if not why:
                    free = memory_headroom(memory, config['memory_guard']) - sum(
                        max(0, run['expected'] - current.get(slot, {}).get('rss_bytes', 0))
                        for slot, run in running.items())
                    for slot in range(len(config['slots'])):
                        if slot in running:
                            continue
                        rerunning = sum(r['job'] in is_rerun for r in running.values())
                        candidates = remaining + (reruns if rerunning < policy['rerun_slots'] else [])
                        busy = collections.Counter(r['job'][0] for r in running.values())
                        job = choose(candidates, expected, free, not running, busy, config['tool_slots'])
                        if job is None:
                            break
                        (reruns if job in is_rerun else remaining).remove(job)
                        running[slot] = dict(process=spawn(slot, job), job=job, expected=expected(job))
                        free -= expected(job)
                if not running and not reruns and not remaining:
                    terminal = 'complete' if not set_aside else 'interrupted'
                    reason = 'jobs set aside: '+str(len(set_aside)) if set_aside else None
                    break
                if time.monotonic()-sampled_at >= policy['refresh_seconds']:
                    samples, sampled_at = peak_samples(root, config, sizes), time.monotonic()
                    expectations.clear()
                if time.monotonic()-published >= config['publish_seconds']:
                    publish_state('waiting_memory' if why else 'running', why)
                    published = time.monotonic()
                time.sleep(config['poll_seconds'])
        finally:
            for run in running.values():
                if run['process'].poll() is None:
                    run['process'].terminate()
            end = time.monotonic()+8
            while any(r['process'].poll() is None for r in running.values()) and time.monotonic() < end:
                time.sleep(.05)
            stop_children()
            for run in running.values():
                run['process'].wait()
            reap()
            running.clear()
            publish_state(terminal or 'interrupted', reason)
        return 0 if terminal == 'complete' else 1


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('root', type=Path)
    parser.add_argument('--job', nargs=2, metavar=('TOOL', 'INDEX'))
    parser.add_argument('--slot', type=int)
    parser.add_argument('--parent-pid', type=int)
    args = parser.parse_args()
    root = args.root.resolve()
    if args.job:
        raise SystemExit(run_job(root, args.job[0], int(args.job[1]), args.slot, args.parent_pid))
    raise SystemExit(supervise(root))
