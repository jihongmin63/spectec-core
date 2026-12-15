#!/usr/bin/env python3
"""Run one resumable CLI sweep and publish live, atomic progress snapshots."""
import argparse
import ctypes
import datetime as dt
import fcntl
import hashlib
import json
import math
import os
from pathlib import Path
import signal
import subprocess
import time

VERDICTS = ('YES', 'NO', 'MAYBE', 'TIMEOUT', 'ERROR', 'DEGENERATE')
KST = dt.timezone(dt.timedelta(hours=9), 'KST')


def stamp():
    return dt.datetime.now(KST).isoformat(timespec='seconds')


def read_rows(path):
    if not path.exists():
        return []
    text = path.read_text()
    lines = text[:text.rfind('\n') + 1].splitlines()
    if not lines:
        return []
    if not lines.pop(0).startswith('# spectec-termination-v1\t'):
        raise ValueError('Unrecognized result header')
    rows, seen = [], set()
    for line in lines:
        fields = line.split('\t')
        if len(fields) != 6:
            raise ValueError('Expected six result fields')
        symbol, tool, verdict, stats, secs, detail = fields
        seconds = float(secs)
        if not math.isfinite(seconds) or seconds < 0 or verdict not in VERDICTS:
            raise ValueError('Invalid time or verdict')
        if (verdict == 'ERROR') != bool(detail):
            raise ValueError('Invalid verdict detail')
        key = (symbol, tool)
        if key in seen:
            raise ValueError('Duplicate symbol/tool result')
        seen.add(key)
        rows.append(dict(symbol=symbol, tool=tool, verdict=verdict,
                         stats=stats, seconds=seconds, detail=detail))
    return rows


def summarize(rows, jobs, timeout, *, running, exit_code):
    expected = set(jobs)
    if len(expected) != len(jobs):
        raise ValueError('Duplicate configured job')
    done = set()
    counts = {tool: dict.fromkeys(VERDICTS, 0) | {'seconds': 0.0, 'completed': 0}
              for _, tool in jobs}
    for row in rows:
        key = (row['symbol'], row['tool'])
        if key not in expected or key in done:
            raise ValueError('Unexpected or duplicate result job')
        done.add(key)
        c = counts[row['tool']]
        c[row['verdict']] += 1
        c['seconds'] += row['seconds']
        c['completed'] += 1
    pending = [job for job in jobs if job not in done]
    state = ('running' if running else
             'complete' if not pending and exit_code in (0, 1) else 'interrupted')
    return dict(state=state, completed=len(done), total=len(jobs), remaining=len(pending),
                percent=100 * len(done) / len(jobs) if jobs else 100,
                next_job=list(pending[0]) if pending else None,
                remaining_budget_seconds=len(pending) * timeout,
                planning_remaining_seconds=len(pending) * 600,
                solver_seconds=sum(row['seconds'] for row in rows), per_tool=counts,
                last_result=rows[-1] if rows else None, exit_code=exit_code)


def atomic_write(path, text):
    tmp = path.with_name(path.name + '.tmp')
    tmp.write_text(text)
    tmp.replace(path)


def publish(run, summary):
    atomic_write(run / 'progress.json', json.dumps(summary, ensure_ascii=False, indent=2) + '\n')
    columns = ['tool', 'completed', *VERDICTS, 'seconds']
    table = ['\t'.join(columns)]
    for tool, counts in summary['per_tool'].items():
        table.append('\t'.join([tool] + [str(counts[k]) for k in columns[1:]]))
    atomic_write(run / 'summary.tsv', '\n'.join(table) + '\n')
    next_job = summary['next_job']
    lines = [
        'P4 전체 종료성 비교 — 진행 상태',
        f"갱신: {summary['updated_at']} (15초 간격; 오래된 시각이면 실행 상태 확인 필요)",
        f"상태: {summary['state']}",
        f"완료: {summary['completed']:,} / {summary['total']:,} ({summary['percent']:.2f}%)",
        f"이번 실행 시작: {summary['started_at']}",
        f"최초 측정 시작: {summary.get('first_started_at', summary['started_at'])}",
        f"자동 중단 시한: {summary.get('deadline_at', '-')}",
        f"이번 실행 경과: {summary['session_seconds']/3600:.2f}시간",
        f"제한: 심볼·도구당 {summary['timeout_seconds']/60:g}분, 직렬 1회",
        f"현재/다음 조합: {next_job[0]} / {next_job[1]}" if next_job else '남은 조합 없음',
        f"이 조합 대기 경과(전처리 포함): {summary['current_job_seconds']:.0f}초",
        f"자동 중단까지: {summary.get('until_deadline_seconds', 0)/3600:.2f}시간",
        f"남은 검사 예산 합: 최대 {summary['remaining_budget_seconds']/86400:.2f}일 + 전처리",
        '작은 슬라이스부터 실행하므로 초기 실측 평균은 전체 ETA로 사용하지 않습니다.',
        'TIMEOUT/MAYBE는 미증명이며, NO는 원명세 비종료의 확정 판정이 아닙니다.',
        'raw results.tsv는 매 실행 완료 직후 저장됩니다. 재측정 값과 혼합하지 않습니다.',
        '', *table,
    ]
    if summary.get('error'):
        lines += ['', '오류: ' + summary['error']]
    atomic_write(run / 'STATUS.txt', '\n'.join(lines) + '\n')


def live_identity(pid):
    try:
        stat = Path(f'/proc/{pid}/stat').read_text().rsplit(')', 1)[1].split()
        return stat[19] if stat[0] != 'Z' else None
    except FileNotFoundError:
        return None


def descendants(pid):
    parents = {}
    for stat in Path('/proc').glob('[0-9]*/stat'):
        try:
            fields = stat.read_text().rsplit(')', 1)[1].split()
            parents[int(stat.parent.name)] = int(fields[1])
        except (OSError, ValueError, IndexError):
            pass
    found = {pid}
    while True:
        expanded = found | {p for p, parent in parents.items() if parent in found}
        if expanded == found:
            break
        found = expanded
    return {p: identity for p in found - {pid} if (identity := live_identity(p)) is not None}


def stop_children():
    # As a Linux subreaper, this supervisor also owns orphaned solver sessions.
    # Rescan after TERM: a solver may fork another process while shutting down.
    # A killed solver holding tens of GiB can take far longer than a second to
    # release its memory and leave the process table, so wait for it.
    deadline = time.monotonic() + 120
    attempt = 0
    while time.monotonic() < deadline:
        owned = descendants(os.getpid())
        if not owned:
            return
        sig = signal.SIGTERM if attempt == 0 else signal.SIGKILL
        for pid, identity in owned.items():
            if live_identity(pid) == identity:
                try:
                    os.kill(pid, sig)
                except ProcessLookupError:
                    pass
        time.sleep(2 if attempt == 0 else 0.05 if attempt < 21 else 0.5)
        attempt += 1
    if descendants(os.getpid()):
        raise RuntimeError('Child processes could not be stopped')


def verify_inputs(run):
    manifest = run / 'manifest.json'
    if manifest.exists():
        for record in json.loads(manifest.read_text())['files']:
            with open(record['path'], 'rb') as stream:
                actual = hashlib.file_digest(stream, 'sha256').hexdigest()
            if actual != record['sha256']:
                raise RuntimeError('Measurement input changed: ' + record['path'])


def supervise(run):
    config = json.loads((run / 'config.json').read_text())
    jobs = [tuple(job) for job in config['jobs']]
    timeout = config['timeout_seconds']
    digest = hashlib.sha256(json.dumps(config, sort_keys=True).encode()).hexdigest()
    digest_path = run / 'supervisor-config.sha256'
    if digest_path.exists() and digest_path.read_text().strip() != digest:
        raise RuntimeError('Supervisor configuration changed; use a new run directory')
    verify_inputs(run)
    atomic_write(digest_path, digest + '\n')
    old_path = run / 'process.json'
    if old_path.exists():
        old = json.loads(old_path.read_text())
        if old.get('boot_id') == Path('/proc/sys/kernel/random/boot_id').read_text().strip():
            if old.get('child_start') and live_identity(old['child_pid']) == old['child_start']:
                raise RuntimeError('Previous CLI is still running; do not start a second sweep')
    # Existing complete rows are preserved; the CLI validates their configuration.
    rows = read_rows(run / 'results.tsv')
    started, since = stamp(), time.monotonic()
    clock_path = run / 'run-clock.json'
    if clock_path.exists():
        clock = json.loads(clock_path.read_text())
    else:
        now = time.time()
        clock = dict(first_started_at=started, start_epoch=now,
                     deadline_epoch=now + config.get('max_wall_seconds', 604800))
        atomic_write(clock_path, json.dumps(clock, indent=2) + '\n')
    deadline = clock['deadline_epoch']

    def snapshot(code, running, job_since):
        s = summarize(read_rows(run/'results.tsv'), jobs, timeout, running=running, exit_code=code)
        s.update(updated_at=stamp(), started_at=started, timeout_seconds=timeout,
                 first_started_at=clock['first_started_at'],
                 deadline_at=dt.datetime.fromtimestamp(deadline, KST).isoformat(timespec='seconds'),
                 until_deadline_seconds=max(0, deadline-time.time()),
                 session_seconds=time.monotonic()-since,
                 current_job_seconds=time.monotonic()-job_since,
                 load_average=list(os.getloadavg()),
                 supervisor_pid=os.getpid())
        return s

    if time.time() >= deadline:
        s = snapshot(None, False, since)
        s['state'] = 'deadline_reached'
        publish(run, s)
        return 1
    libc = ctypes.CDLL(None, use_errno=True)
    if libc.prctl(36, 1, 0, 0, 0) != 0:  # PR_SET_CHILD_SUBREAPER
        raise OSError(ctypes.get_errno(), 'Cannot supervise orphaned solvers')
    with (run / 'logs/cli.stdout').open('a') as out, (run / 'logs/cli.stderr').open('a') as err:
        output_start, error_start = out.tell(), err.tell()
        child = subprocess.Popen(config['command'], cwd=config['cwd'], env=config['environment'],
                                 stdin=subprocess.DEVNULL, stdout=out, stderr=err, start_new_session=True)
        process = dict(supervisor_pid=os.getpid(), child_pid=child.pid,
                       child_start=live_identity(child.pid), started_at=started,
                       boot_id=Path('/proc/sys/kernel/random/boot_id').read_text().strip())
        atomic_write(old_path, json.dumps(process, indent=2) + '\n')
        stop = False

        def request_stop(*_):
            nonlocal stop
            stop = True

        signal.signal(signal.SIGTERM, request_stop)
        signal.signal(signal.SIGINT, request_stop)
        previous_job, job_since = None, since
        try:
            while True:
                deadline_reached = time.time() >= deadline
                requested_stop = stop or (run / 'stop.request').exists()
                if deadline_reached or requested_stop:
                    stop_children()
                    child.wait()
                code = child.poll()
                if code is not None:
                    stop_children()
                s = snapshot(code, code is None, job_since)
                s['child_pid'] = child.pid
                if s['next_job'] != previous_job:
                    previous_job, job_since = s['next_job'], time.monotonic()
                    s['current_job_seconds'] = 0
                if deadline_reached:
                    s['state'] = 'deadline_reached'
                elif requested_stop:
                    s['state'] = 'stopped'
                if code is not None:
                    with (run/'logs/cli.stdout').open() as stream:
                        stream.seek(output_start)
                        output = stream.read()
                    with (run/'logs/cli.stderr').open() as stream:
                        stream.seek(error_start)
                        errors = stream.read()
                    fatal = [line for line in (output+'\n'+errors).splitlines()
                             if line.startswith(('ERROR:', 'error:', 'Fatal error:'))]
                    if fatal:
                        s['state'] = 'interrupted'
                        s['error'] = '\n'.join(fatal)
                publish(run, s)
                if code is not None:
                    return 0 if s['state'] == 'complete' else 1
                for _ in range(15):
                    if stop or child.poll() is not None or time.time() >= deadline or (run/'stop.request').exists():
                        break
                    time.sleep(1)
        except BaseException as error:
            stop_children()
            child.wait()
            atomic_write(run / 'monitor-error.txt', stamp() + '\n' + repr(error) + '\n')
            raise


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('run_dir', type=Path)
    args = parser.parse_args()
    run = args.run_dir.resolve()
    with (run / 'supervisor.lock').open('a') as lock:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        try:
            return supervise(run)
        except Exception as error:
            previous = run/'progress.json'
            if previous.exists():
                summary = json.loads(previous.read_text())
                summary.update(state='interrupted', updated_at=stamp(), error=str(error))
                publish(run, summary)
            raise


if __name__ == '__main__':
    raise SystemExit(main())
