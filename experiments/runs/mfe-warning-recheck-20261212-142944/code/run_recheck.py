#!/usr/bin/env python3
"""Run MFE CRC+ChC on the recheck inputs the way the spectec CLI (289174eb) does.

Mirrors lib/rewrite/mfe.ml `run_mfe` + `crc_verdict`/`chc_verdict` and
lib/rewrite/subproc.ml's launcher (`ulimit -s unlimited`, then exec): the feed
(load line, module, check commands) is given on stdin from a file; stdout and
stderr are one stream; the check clock starts at the first "MFE> " prompt, the
load has its own 240 s and the check TIMEOUT s; the run ends once "Coherence
checking of " is followed by a prompt flood of 200 characters, and verdicts are
read from the whitespace-normalized stream. `seconds` is the wall time of the
whole Maude run (the CLI's Subproc.timed around `check`).

Each worker owns one CPU (taskset, nice 19). A memory guard keeps this run out
of the way of a measurement sharing the machine: a job starts only when the
cgroup and the host both have at least its source peak RSS x 1.5 + GUARD free,
and a running job is killed and requeued once either falls below GUARD. GUARD
(14 GiB of raw room) lies above the point where termination_full.py's monitor
acts (12 GiB after reclaimable cache, i.e. about 7 GiB raw), so that monitor
never fires while a job of this run holds memory. After a kill no job starts
until RESUME_ROOM is free again. run.json keeps every argument.
"""
import argparse
import datetime
import json
import os
from pathlib import Path
import queue
import re
import signal
import subprocess
import threading
import time

KST = datetime.timezone(datetime.timedelta(hours=9))
LOAD_MARKER = b'MFE> '
COHERENCE = b'Coherence checking of '
WARNING = re.compile(rb'is\s+used\s+before\s+it\s+is\s+bound')
CAP = 128 * 2**20


def now():
    return datetime.datetime.now(KST).isoformat(timespec='seconds')


def trailing_prompt_run(data):
    n = len(data)
    i = n - 1
    while i >= 0 and data[i] in b'> \n\r\t':
        i -= 1
    return n - 1 - i


def normalize_ws(data):
    return re.sub(r'[ \t\n\r]+', ' ', data.decode('utf-8', 'replace'))


def crc_verdict(norm, timed_out):
    if 'The specification is confluent.' in norm or 'The specification is locally-confluent.' in norm:
        return 'YES'
    if 'The following critical pairs must be proved joinable' in norm:
        return 'MAYBE'
    return 'TIMEOUT' if timed_out else 'ERROR'


def chc_verdict(norm, timed_out):
    if 'no rewrite with rules can happen at non-overlapping positions of equations left-hand sides' in norm:
        return 'YES'
    if 'Coherence checking of ' in norm:
        return 'MAYBE'
    return 'TIMEOUT' if timed_out else 'ERROR'


def memory_room():
    """min(cgroup max - current, host MemAvailable) in bytes."""
    base = Path('/sys/fs/cgroup')
    room = []
    maximum = (base/'memory.max').read_text().strip()
    if maximum != 'max':
        room.append(int(maximum) - int((base/'memory.current').read_text()))
    for line in Path('/proc/meminfo').read_text().splitlines():
        if line.startswith('MemAvailable:'):
            room.append(int(line.split()[1]) * 1024)
    return min(room)


def rss(pid):
    try:
        for line in Path(f'/proc/{pid}/status').read_text().splitlines():
            if line.startswith('VmRSS:'):
                return int(line.split()[1]) * 1024
    except OSError:
        pass
    return 0


def run_one(args, cpu, feed, out_dir, need, stop):
    """Run Maude on FEED; return a result dict (verdict GUARD_KILLED if the memory guard fired)."""
    out_dir.mkdir(parents=True)
    env = dict(os.environ, MAUDE_LIB=str(Path(args.maude).parent), TZ='Asia/Seoul', LC_ALL='C.UTF-8')
    started, t_start = now(), time.monotonic()
    with feed.open('rb') as stdin:
        # As the CLI's Subproc launcher: unlimited stack, then exec the tool.
        child = subprocess.Popen(['/bin/sh', '-c', 'ulimit -s unlimited 2>/dev/null; exec "$@"', 'sh',
                                  'taskset', '-c', str(cpu), 'nice', '-n', '19', args.maude, '-no-banner'],
                                 stdin=stdin, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                                 env=env, start_new_session=True)
    buf = bytearray()
    lock = threading.Lock()

    def reader():
        while True:
            data = os.read(child.stdout.fileno(), 65536)
            if not data:
                break
            with lock:
                buf.extend(data)
    thread = threading.Thread(target=reader, daemon=True)
    thread.start()
    check_t0, timed_out, guard, peak, done = None, False, False, 0, False
    total = args.load_budget + args.timeout
    while True:
        time.sleep(0.25)
        peak = max(peak, rss(child.pid))
        with lock:
            if check_t0 is None and LOAD_MARKER in buf:
                check_t0 = time.monotonic()
            if check_t0 is not None and COHERENCE in buf and trailing_prompt_run(buf) >= 200:
                done = True
        if done or child.poll() is not None:
            break
        elapsed = time.monotonic() - t_start
        if (check_t0 is not None and time.monotonic() - check_t0 > args.timeout) or elapsed > total:
            timed_out = True
            break
        if memory_room() < args.guard or stop.is_set() or (args.out/'stop.request').exists():
            guard = True
            break
    if child.poll() is None:
        os.killpg(child.pid, signal.SIGKILL)
    child.wait()
    thread.join()
    seconds = time.monotonic() - t_start
    data = bytes(buf)
    (out_dir/'output.log').write_bytes(data[:CAP])
    if len(data) > CAP:
        (out_dir/'output.truncated').write_text(f'{len(data)}\n')
    norm = normalize_ws(data)
    result = dict(started_at=started, finished_at=now(), cpu=cpu, seconds=round(seconds, 1),
                  check_started=check_t0 is not None, timed_out=timed_out, peak_rss_bytes=peak,
                  warnings=len(WARNING.findall(data)), output_bytes=len(data), needed_room_bytes=need)
    if guard:
        result.update(crc='GUARD_KILLED', chc='GUARD_KILLED')
    else:
        result.update(crc=crc_verdict(norm, timed_out), chc=chc_verdict(norm, timed_out))
    (out_dir/'result.json').write_text(json.dumps(result, indent=1)+'\n')
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--inputs', type=Path, required=True)
    parser.add_argument('--out', type=Path, required=True, help='new directory')
    parser.add_argument('--variant', action='append', choices=['original', 'fixed'], required=True)
    parser.add_argument('--only', nargs='*', help='job indexes (default: all in manifest)')
    parser.add_argument('--cpus', default='30,31')
    parser.add_argument('--maude', default='/root/spectec-core/spectec/tools/maude/maude')
    parser.add_argument('--timeout', type=int, default=1800)
    parser.add_argument('--load-budget', type=int, default=240)
    parser.add_argument('--guard', type=int, default=14 * 2**30)
    parser.add_argument('--resume-room', type=int, default=30 * 2**30)
    parser.add_argument('--max-guard-retries', type=int, default=20)
    parser.add_argument('--min-source-seconds', type=float, default=0)
    parser.add_argument('--max-source-seconds', type=float, default=float('inf'))
    parser.add_argument('--order', choices=['shortest', 'longest'], default='shortest')
    args = parser.parse_args()
    manifest = json.loads((args.inputs/'manifest.json').read_text())
    if args.only:
        manifest = [e for e in manifest if f"{e['index']:04d}" in {f'{int(i):04d}' for i in args.only}]
    manifest = [e for e in manifest if args.min_source_seconds <= e['source_seconds'] <= args.max_source_seconds]
    manifest.sort(key=lambda e: e['source_seconds'] if args.order == 'shortest' else -e['source_seconds'])
    args.out.mkdir(parents=True)
    (args.out/'run.json').write_text(json.dumps(dict(argv=vars(args) | dict(inputs=str(args.inputs), out=str(args.out)),
                                                     started_at=now(), pid=os.getpid()), indent=1, default=str)+'\n')
    work = queue.Queue()
    for entry in manifest:
        for variant in args.variant:
            work.put((entry, variant, 1))
    log_lock = threading.Lock()
    results_path = args.out/'results.tsv'
    with results_path.open('w') as stream:
        stream.write('index\trepresentative\tvariant\tattempt\tcrc\tchc\tseconds\ttimed_out\twarnings\tpeak_rss_bytes\tcpu\tstarted_at\tfinished_at\n')
    stop = threading.Event()
    calm = threading.Event()  # cleared by a guard kill until RESUME_ROOM is free
    calm.set()
    stop_file = args.out/'stop.request'
    pending = [len(manifest) * len(args.variant)]

    def log(message):
        with log_lock, (args.out/'events.log').open('a') as stream:
            stream.write(f'{now()} {message}\n')

    def worker(cpu):
        while True:
            if stop_file.exists():
                stop.set()
                return
            try:
                entry, variant, attempt = work.get_nowait()
            except queue.Empty:
                with log_lock:
                    if pending[0] == 0:
                        return
                time.sleep(5)
                continue
            need = int(entry['source_peak_rss_bytes'] * 1.5) + args.guard
            while not stop_file.exists():
                room = memory_room()
                if not calm.is_set() and room >= args.resume_room:
                    calm.set()
                    log(f'resume room {room / 2**30:.1f} GiB')
                if calm.is_set() and room >= need:
                    break
                time.sleep(10)
            if stop_file.exists():
                stop.set()
                return
            name = f"{entry['index']:04d}-{variant}-{attempt}"
            feed = args.inputs/f"{entry['index']:04d}"/f'{variant}.maude'
            log(f'start {name} {entry["representative"]} cpu={cpu}')
            result = run_one(args, cpu, feed, args.out/'jobs'/name, need, stop)
            log(f'end {name} crc={result["crc"]} chc={result["chc"]} {result["seconds"]}s warnings={result["warnings"]}')
            if result['crc'] == 'GUARD_KILLED':
                calm.clear()
            with log_lock:
                with results_path.open('a') as stream:
                    stream.write('\t'.join(str(x) for x in (
                        entry['index'], entry['representative'], variant, attempt, result['crc'], result['chc'],
                        result['seconds'], result['timed_out'], result['warnings'], result['peak_rss_bytes'],
                        cpu, result['started_at'], result['finished_at'])) + '\n')
                if result['crc'] == 'GUARD_KILLED' and attempt < args.max_guard_retries and not stop.is_set():
                    work.put((entry, variant, attempt + 1))
                else:
                    pending[0] -= 1
    threads = [threading.Thread(target=worker, args=(int(c),)) for c in args.cpus.split(',')]
    for t in threads:
        t.start()
    for t in threads:
        t.join()
    state = 'stopped' if stop.is_set() else 'complete'
    (args.out/'state.json').write_text(json.dumps(dict(state=state, finished_at=now()), indent=1)+'\n')
    log(state)


if __name__ == '__main__':
    main()
