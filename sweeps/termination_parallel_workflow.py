#!/usr/bin/env python3
"""Run isolated pilots and, only after their gates pass, the full benchmark."""
import argparse
import ctypes
import fcntl
import hashlib
import json
import os
from pathlib import Path
import signal
import statistics
import subprocess
import sys
import time

from termination_monitor import atomic_write, read_rows, stamp, stop_children, verify_inputs
from termination_parallel_report import collect_parallel, publish_parallel


def compare_pilots(serial, parallel):
    ratios=[]
    for tool, rows in serial.items():
        other={r['symbol']:r for r in parallel.get(tool,[])}
        for row in rows:
            match=other.get(row['symbol'])
            if row['verdict']=='YES' and row['seconds']>=5 and match and match['verdict']=='YES':
                ratios.append(dict(tool=tool,symbol=row['symbol'],ratio=match['seconds']/row['seconds']))
    values=[r['ratio'] for r in ratios]
    median=statistics.median(values) if values else None
    worst=max(values) if values else None
    return dict(eligible_pairs=len(ratios),ratios=ratios,median=median,worst=worst,
                requires_review=bool(values and (median>1.2 or worst>1.5)),
                note='Single-run diagnostic, not a statistical claim; empty set leaves slowdown unmeasured')


def run_workflow(root):
    root=Path(root).resolve()
    workflow=json.loads((root/'workflow.json').read_text())
    (root/'logs').mkdir(exist_ok=True)
    stopped=False
    child=None
    last=None

    def stop(*_):
        nonlocal stopped
        stopped=True

    with (root/'workflow.lock').open('a') as lock:
        try: fcntl.flock(lock,fcntl.LOCK_EX|fcntl.LOCK_NB)
        except BlockingIOError: return 2
        digest=hashlib.sha256(json.dumps(workflow,sort_keys=True).encode()).hexdigest()
        marker=root/'workflow.sha256'
        if marker.exists() and marker.read_text().strip()!=digest:
            raise ValueError('Workflow changed; use a new experiment directory')
        verify_inputs(root)
        atomic_write(marker,digest+'\n')
        signal.signal(signal.SIGTERM,stop)
        signal.signal(signal.SIGINT,stop)
        if ctypes.CDLL(None,use_errno=True).prctl(36,1,0,0,0)!=0:
            raise RuntimeError('Cannot supervise workflow descendants')
        try:
            for phase in workflow['phases']:
                if phase in ('.','..') or '/' in phase:
                    raise ValueError('Unsafe phase path')
                if stopped or (root/'stop.request').exists() or time.time()>=workflow['deadline_epoch']:
                    if last:
                        last.update(state='deadline_reached' if time.time()>=workflow['deadline_epoch'] else 'stopped',updated_at=stamp())
                        publish_parallel(root,last)
                    return 1
                directory=root/phase
                config=json.loads((directory/'config.json').read_text())
                if config['deadline_epoch']!=workflow['deadline_epoch']:
                    raise ValueError('Phase deadline does not match the original deadline')
                last=collect_parallel(directory,config)
                last.update(phase=phase,workflow_pid=os.getpid())
                publish_parallel(root,last)
                with (root/'logs'/f'{phase}.log').open('a') as log:
                    child=subprocess.Popen([sys.executable,str(Path(__file__).with_name('termination_parallel.py')),
                                            str(directory)],stdin=subprocess.DEVNULL,stdout=log,stderr=log,
                                           start_new_session=True)
                    published=0.
                    while child.poll() is None:
                        if stopped or (root/'stop.request').exists() or time.time()>=workflow['deadline_epoch']:
                            (directory/'stop.request').touch()
                        if time.monotonic()-published>=15:
                            progress=directory/'progress.json'
                            if progress.exists():
                                last=json.loads(progress.read_text())
                                last.update(phase=phase,workflow_pid=os.getpid())
                                publish_parallel(root,last)
                            published=time.monotonic()
                        time.sleep(.25)
                progress=directory/'progress.json'
                if not progress.exists():
                    last.update(state='interrupted',reason='phase supervisor produced no progress',updated_at=stamp())
                    publish_parallel(root,last)
                    return 1
                last=json.loads(progress.read_text())
                last.update(phase=phase,workflow_pid=os.getpid())
                publish_parallel(root,last)
                if child.returncode!=0 or last['state']!='complete':
                    return 1
                if phase!='full' and any(s['ERROR'] for s in last['per_tool'].values()):
                    last.update(state='preflight_failed',reason='ERROR result in preflight',updated_at=stamp())
                    publish_parallel(root,last)
                    return 1
                if phase=='pilot-parallel':
                    read=lambda stage:{tool:read_rows(root/stage/'tools'/tool/'results.tsv') for tool in config['tools']}
                    comparison=compare_pilots(read('pilot-serial'),read('pilot-parallel'))
                    atomic_write(root/'pilot-comparison.json',json.dumps(comparison,indent=2)+'\n')
                    if comparison['requires_review']:
                        last.update(state='preflight_failed',reason='parallel slowdown requires investigation',updated_at=stamp())
                        publish_parallel(root,last)
                        return 1
            return 0
        finally:
            if child is not None and child.poll() is None:
                child.terminate()
                try: child.wait(timeout=6)
                except subprocess.TimeoutExpired: pass
            if child is not None:
                stop_children()
                child.wait()


if __name__=='__main__':
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument('run_dir',type=Path)
    args=parser.parse_args()
    raise SystemExit(run_workflow(args.run_dir))
