#!/usr/bin/env python3
"""Supervise independent prover queues with a shared immutable deadline."""
import argparse
import ctypes
import fcntl
import json
import os
from pathlib import Path
import signal
import subprocess
import sys
import time

from termination_monitor import atomic_write, live_identity, stamp, stop_children
from termination_parallel_resources import (capabilities, topology_snapshot, validate_resources,
                                            system_memory_snapshot, memory_guard_reason)
from termination_parallel_report import collect_parallel, publish_parallel
from termination_parallel_worker import fixed_config, reap_orphans


def supervise_parallel(run):
    run=Path(run).resolve()
    config=json.loads((run/'config.json').read_text())
    (run/'logs').mkdir(exist_ok=True)
    children, streams, queued = {}, [], list(config['tools'])
    stopping=False
    terminal,reason=None,None

    def mark_not_started(state,why):
        for tool in queued:
            directory=run/'tools'/tool
            directory.mkdir(parents=True,exist_ok=True)
            path=directory/'worker-state.json'
            if path.exists():
                previous=json.loads(path.read_text())
                if (previous.get('boot_id')==Path('/proc/sys/kernel/random/boot_id').read_text().strip()
                        and previous.get('pid') and live_identity(previous['pid'])==previous.get('start_ticks')):
                    continue
            atomic_write(directory/'worker-state.json',json.dumps(dict(tool=tool,state=state,
                reason=why,updated_at=stamp()))+'\n')

    def request_stop(*_):
        nonlocal stopping
        stopping=True

    def snapshot():
        summary=collect_parallel(run,config)
        if terminal:
            summary.update(state=terminal,reason=reason)
        summary['supervisor_pid']=os.getpid()
        summary['supervisor_start_ticks']=live_identity(os.getpid())
        if config['memory_mode']=='system_watchdog':
            summary['system_memory']=system_memory_snapshot()
        publish_parallel(run,summary)
        return summary

    with (run/'supervisor.lock').open('a') as lock:
        try:
            fcntl.flock(lock,fcntl.LOCK_EX|fcntl.LOCK_NB)
        except BlockingIOError:
            return 2
        try:
            config=fixed_config(run,run/'supervisor-config.sha256')
            if time.time()>=config['deadline_epoch']:
                terminal,reason='deadline_reached','absolute deadline before launch'
                mark_not_started(terminal,reason);snapshot();return 1
            if (run/'stop.request').exists():
                terminal,reason='stopped','stop.request before launch'
                mark_not_started(terminal,reason);snapshot();return 1
            validate_resources(config,topology_snapshot(),capabilities(config.get('cgroup_root')))
            maximum=config.get('max_parallel',len(queued))
            if not isinstance(maximum,int) or not 1<=maximum<=len(queued):
                raise ValueError('Invalid max_parallel')
            poll=config.get('poll_seconds',1.)
            if not 0<poll<=1:
                raise ValueError('poll_seconds must be in (0, 1]')
            if ctypes.CDLL(None,use_errno=True).prctl(36,1,0,0,0)!=0:
                raise RuntimeError('Cannot enable supervisor subreaper')
            signal.signal(signal.SIGTERM,request_stop)
            signal.signal(signal.SIGINT,request_stop)
            os.sched_setaffinity(0,config.get('monitor_cpus',sorted(os.sched_getaffinity(0))))
            mono_deadline=time.monotonic()+max(0,config['deadline_epoch']-time.time())
            boot=Path('/proc/sys/kernel/random/boot_id').read_text().strip()
            for tool in queued:
                state_file=run/'tools'/tool/'worker-state.json'
                if state_file.exists():
                    old=json.loads(state_file.read_text())
                    if old.get('boot_id')==boot and old.get('pid') and live_identity(old['pid'])==old.get('start_ticks'):
                        raise RuntimeError('Previous worker is still alive: '+tool)
            awaiting_header=None
            last_publish=0.
            while True:
                for child in children.values(): child.poll()
                running={t:p for t,p in children.items() if p.returncode is None}
                if stopping or (run/'stop.request').exists():
                    terminal,reason='stopped','stop requested'
                elif time.time()>=config['deadline_epoch'] or time.monotonic()>=mono_deadline:
                    terminal,reason='deadline_reached','absolute deadline'
                elif config['memory_mode']=='system_watchdog':
                    why=memory_guard_reason(system_memory_snapshot(),config['memory_guard'])
                    if why: terminal,reason='resource_limited',why
                # A global memory shortage invalidates continued comparison;
                # stop the remaining tools, without touching unrelated work.
                for tool in children:
                    path=run/'tools'/tool/'worker-state.json'
                    state=json.loads(path.read_text()) if path.exists() else {}
                    code=children[tool].returncode
                    # An earlier completed run cannot certify this worker's
                    # launch: it may fail before publishing its starting state.
                    if code is not None and (state.get('state') in (None,'starting','running')
                            or code!=0 and state.get('state')=='complete'):
                        state.update(tool=tool,state='interrupted',reason=f'worker exit {code}',updated_at=stamp())
                        atomic_write(path,json.dumps(state)+'\n')
                        terminal,reason='interrupted',f'{tool}: worker supervisor exited unexpectedly ({code})'
                    elif state.get('state')=='resource_limited':
                        terminal,reason='resource_limited',f"{tool}: {state.get('reason')}"
                if terminal:
                    mark_not_started(terminal,reason)
                    queued.clear()
                    for tool in running:
                        (run/'tools'/tool/'stop.request').touch()
                if awaiting_header:
                    path=run/'tools'/awaiting_header/'results.tsv'
                    if (path.exists() and path.stat().st_size>0) or children[awaiting_header].poll() is not None:
                        awaiting_header=None
                if not terminal and queued and len(running)<maximum and awaiting_header is None:
                    tool=queued.pop(0)
                    directory=run/'tools'/tool
                    (directory/'logs').mkdir(parents=True,exist_ok=True)
                    stream=(directory/'logs/worker.log').open('a')
                    streams.append(stream)
                    # The worker validates against the original permitted CPU
                    # topology, then pins its own lightweight monitor separately.
                    cpus=','.join(sorted(config['topology'],key=int))
                    command=['/usr/bin/taskset','-c',cpus,sys.executable,
                             str(Path(__file__).with_name('termination_parallel_worker.py')),str(run),tool]
                    children[tool]=subprocess.Popen(command,stdin=subprocess.DEVNULL,stdout=stream,
                                                   stderr=stream,start_new_session=True)
                    awaiting_header=tool
                    running[tool]=children[tool]
                    last_publish=0
                now=time.monotonic()
                if now-last_publish>=config.get('publish_seconds',15.) or not running and not queued:
                    for tool,child in children.items():
                        if child.returncode is not None:
                            path=run/'tools'/tool/'worker-state.json'
                            state=json.loads(path.read_text()) if path.exists() else {}
                            if state.get('state') in (None,'starting','running'):
                                state.update(tool=tool,state='interrupted',reason=f'worker exit {child.returncode}',updated_at=stamp())
                                atomic_write(path,json.dumps(state)+'\n')
                    summary=snapshot()
                    last_publish=now
                if not running and not queued:
                    return 0 if summary['state']=='complete' else 1
                reap_orphans({p.pid for p in children.values()})
                time.sleep(poll)
        except Exception as error:
            terminal='blocked_resource_setup' if isinstance(error,PermissionError) else 'interrupted'
            reason=str(error)
            mark_not_started(terminal,reason)
            try: snapshot()
            except Exception:
                atomic_write(run/'supervisor-error.txt',stamp()+'\n'+repr(error)+'\n')
            return 1
        finally:
            for tool,child in children.items():
                if child.poll() is None:
                    (run/'tools'/tool/'stop.request').touch()
            finish=time.monotonic()+5
            while any(p.poll() is None for p in children.values()) and time.monotonic()<finish:
                time.sleep(.05)
            if children:
                stop_children()
            for p in children.values(): p.wait()
            if children: reap_orphans(set())
            for stream in streams: stream.close()


if __name__=='__main__':
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument('run_dir',type=Path)
    args=parser.parse_args()
    raise SystemExit(supervise_parallel(args.run_dir))
