#!/usr/bin/env python3
"""Serial, fresh confluence measurements; one shared lock per child invocation."""
import argparse
import ctypes
import datetime as dt
import fcntl
import hashlib
import json
import os
from pathlib import Path
import signal
import subprocess
import sys
import time

os.environ['TZ'] = 'Asia/Seoul'
time.tzset()
LOCK = Path('/tmp/spectec-execution-agreement-heavy.lock')
CPUS = {6, 7, 22, 23}


def now():
    return dt.datetime.now(dt.timezone(dt.timedelta(hours=9))).isoformat()


def save(path, data):
    tmp = path.with_suffix(path.suffix + '.tmp')
    tmp.write_text(json.dumps(data, ensure_ascii=False, indent=2) + '\n')
    tmp.replace(path)


def sha(path):
    with path.open('rb') as stream:
        return hashlib.file_digest(stream, 'sha256').hexdigest()


def memory():
    base = Path('/sys/fs/cgroup')
    current = int((base/'memory.current').read_text())
    limit = (base/'memory.max').read_text().strip()
    limit = int(limit) if limit != 'max' else 2**63
    return dict(current=current, limit=limit, headroom=limit-current)


def processes():
    result = {}
    for path in Path('/proc').iterdir():
        if not path.name.isdecimal():
            continue
        try:
            fields = (path/'stat').read_text().rsplit(')', 1)[1].split()
            result[int(path.name)] = dict(parent=int(fields[1]), group=int(fields[2]),
                born=fields[19], rss=int(fields[21])*os.sysconf('SC_PAGE_SIZE'))
        except (OSError, ValueError, IndexError):
            continue
    return result


def owned(pid, known, table, adopted_by=None, excluded=frozenset()):
    live = {p for p, birth in known.items() if p in table and table[p]['born'] == birth}
    if pid in table and (pid not in known or table[pid]['born'] == known[pid]):
        live.add(pid)
    # Linux reparents even previously unobserved, setsid() orphans to us.
    # Exclude children that existed before this serial measurement.
    live |= {p for p,s in table.items() if s['parent'] == adopted_by
             and (p,s['born']) not in excluded}
    while True:
        children = {p for p, s in table.items() if s['parent'] in live}
        if children <= live:
            break
        live |= children
    known.update({p: table[p]['born'] for p in live})
    return live


def kill_owned(pid, known, adopted_by=None, excluded=frozenset()):
    table = processes()
    live = owned(pid, known, table, adopted_by, excluded)
    for p in sorted(live, reverse=True):
        try:
            os.kill(p, signal.SIGKILL)
        except ProcessLookupError:
            pass


def subreaper():
    libc = ctypes.CDLL(None, use_errno=True)
    if libc.prctl(36, 1, 0, 0, 0) != 0:  # PR_SET_CHILD_SUBREAPER
        raise OSError(ctypes.get_errno(), 'cannot enable child subreaper')


def verdict_fields(contents, symbol, state):
    rows = contents.strip().splitlines()
    fields = rows[0].split('\t') if len(rows) == 1 else []
    if len(fields) == 4 and fields[0] == symbol and all(fields):
        try:
            float(fields[3])
            return fields
        except ValueError:
            pass
    return [symbol, state if state != 'COMPLETED' else 'INVALID_VERDICT', '-', '-']


def capture_environment(directory):
    return {'SPECTEC_MAUDE_BIN':str(Path(__file__).with_name('capture_mfe.py').resolve()),
            'SPECTEC_MFE_DIR':'/root/spectec-core/spectec/tools/mfe',
            'MFE_CAPTURE_DIR':str((directory/'mfe').resolve()),
            'MFE_REAL_MAUDE':'/root/spectec-core/spectec/tools/maude/maude'}


def measure(directory, argv, *, cwd, wall=300, rss_gib=8, env=None, allowed=(0,)):
    directory.mkdir(parents=True, exist_ok=False)
    report = dict(state='waiting_lock', time_kst=now())
    save(directory/'progress.json', report)
    started_wait = time.monotonic()
    with LOCK.open('a') as lock:
        while True:
            try:
                fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
                break
            except BlockingIOError:
                save(directory/'progress.json', dict(state='waiting_lock', time_kst=now()))
                time.sleep(1)
        rss_limit = int(rss_gib*2**30)
        while memory()['headroom'] < rss_limit + 2*2**30:
            save(directory/'progress.json', dict(state='waiting_memory', time_kst=now(), memory=memory()))
            time.sleep(5)
        child_env = dict(os.environ, TZ='Asia/Seoul', **(env or {}))
        argv = list(map(str, argv))
        save(directory/'command.json', dict(argv=argv, cwd=str(cwd), started_kst=now(),
            wait_s=time.monotonic()-started_wait, wall_limit_s=wall, rss_limit_bytes=rss_limit,
            affinity=sorted(CPUS), memory=memory(), environment_overrides=env or {}))
        known = {}
        subreaper()
        adopter = os.getpid()
        excluded = {(p,s['born']) for p,s in processes().items() if s['parent'] == adopter}
        status = 'COMPLETED'
        started = time.monotonic()
        peak = 0
        with (directory/'stdout.log').open('wb') as stdout, (directory/'stderr.log').open('wb') as stderr:
            child = subprocess.Popen(argv, cwd=cwd, env=child_env, stdout=stdout, stderr=stderr,
                start_new_session=True, preexec_fn=lambda: os.sched_setaffinity(0, CPUS))
            known[child.pid] = processes().get(child.pid, {}).get('born', 'already-exited')
            try:
                while child.poll() is None:
                    table = processes()
                    live = owned(child.pid, known, table, adopter, excluded)
                    rss = sum(table[p]['rss'] for p in live)
                    peak = max(peak, rss)
                    elapsed = time.monotonic()-started
                    save(directory/'progress.json', dict(state='running', time_kst=now(), pid=child.pid,
                        elapsed_s=elapsed, rss_bytes=rss, peak_rss_bytes=peak, descendants=len(live)))
                    if rss > rss_limit:
                        status = 'RSS_LIMIT'
                    elif elapsed > wall:
                        status = 'PROCESS_TIME_LIMIT'
                    elif sum((directory/p).stat().st_size for p in ['stdout.log','stderr.log']) > 256*2**20:
                        status = 'OUTPUT_LIMIT'
                    if status != 'COMPLETED':
                        kill_owned(child.pid, known, adopter, excluded)
                        child.wait()
                        break
                    time.sleep(.1)
            finally:
                # The MFE bridge starts its own session. Track descendants by
                # ancestry, not only the original process group, and reap ours.
                kill_owned(child.pid, known, adopter, excluded)
                child.wait()
                # Reap newly adopted descendants before releasing the lock.
                for _ in range(100):
                    table = processes()
                    live = owned(child.pid, known, table, adopter, excluded)
                    if not live:
                        break
                    kill_owned(child.pid, known, adopter, excluded)
                    for p in live:
                        try:
                            os.waitpid(p, os.WNOHANG)
                        except ChildProcessError:
                            pass
                    time.sleep(.01)
                else:
                    raise RuntimeError('owned descendants did not exit; refusing another measurement')
        if status == 'COMPLETED' and child.returncode not in allowed:
            status = 'ERROR'
        report = dict(state=status, returncode=child.returncode, wall_s=time.monotonic()-started,
            peak_rss_bytes=peak, ended_kst=now())
        save(directory/'process.json', report)
        save(directory/'progress.json', report)
    return report


def sweep(out, binary, specs, groups, timeout):
    out, binary, groups = out.resolve(), binary.resolve(), groups.resolve()
    specs = [p.resolve() for p in specs]
    jobs = json.loads(groups.read_text())
    # Fresh directory only: never resume historical TSV rows.
    out.mkdir(parents=True, exist_ok=False)
    save(out/'run.json', dict(started_kst=now(), binary=str(binary), binary_sha256=sha(binary),
        specs=[[str(p),sha(p)] for p in specs], groups_sha256=sha(groups), timeout_s=timeout,
        lock=str(LOCK), jobs=len(jobs), policy='CRC verdict; confluence transfer requires separate premises'))
    with (out/'results.tsv').open('x') as stream:
        stream.write('symbol\tcrc\tcoherence\tcli_seconds\tprocess_state\twall_s\tpeak_rss_bytes\trules\tmembers\n')
        for index, job in enumerate(jobs):
            if (out/'stop.request').exists():
                save(out/'progress.json', dict(state='stopped', completed=index, total=len(jobs),time_kst=now()))
                return
            save(out/'progress.json', dict(state='running', completed=index,total=len(jobs),symbol=job['symbol'],time_kst=now()))
            directory = out/'jobs'/f'{index:04d}'
            raw = directory/'verdict.tsv'
            argv=[binary,'confluence','--timeout',str(timeout),'--symbol',job['symbol'],'--out',raw,*specs]
            result = measure(directory,argv,cwd=binary.parents[1],wall=4*(timeout+240)+120,rss_gib=8,
                env=capture_environment(directory),allowed=(0,1))
            fields=verdict_fields(raw.read_text() if raw.exists() else '',job['symbol'],result['state'])
            stream.write('\t'.join([*fields[:4],result['state'],str(result['wall_s']),str(result['peak_rss_bytes']),str(job['after']),str(len(job['members']))])+'\n')
            stream.flush()
            # Release the lock and let another session's polling waiter acquire it.
            time.sleep(1.1)
        save(out/'progress.json',dict(state='complete',completed=len(jobs),total=len(jobs),time_kst=now()))


def main():
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('mode',choices=['run','sweep'])
    p.add_argument('--out',type=Path,required=True)
    p.add_argument('--cwd',type=Path,default=Path.cwd())
    p.add_argument('--wall',type=float,default=300)
    p.add_argument('--rss-gib',type=float,default=8)
    p.add_argument('--binary',type=Path)
    p.add_argument('--groups',type=Path)
    p.add_argument('--timeout',type=int,default=1800)
    split=sys.argv.index('--') if '--' in sys.argv else len(sys.argv)
    a=p.parse_args(sys.argv[1:split])
    args=sys.argv[split+1:]
    if a.mode=='run':
        result=measure(a.out.resolve(),args,cwd=a.cwd.resolve(),wall=a.wall,rss_gib=a.rss_gib)
        print(json.dumps(result),flush=True)
        sys.exit(0 if result['state']=='COMPLETED' else 1)
    else:
        sweep(a.out,a.binary,list(map(Path,args)),a.groups,a.timeout)

if __name__=='__main__': main()
