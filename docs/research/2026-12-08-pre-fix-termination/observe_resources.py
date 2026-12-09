#!/usr/bin/env python3
"""Append resource observations; never signal or change measurement processes."""
import argparse
import datetime
import json
import os
from pathlib import Path
import shutil
import time


def snapshot(root):
    memory = dict(line.split(':', 1) for line in Path('/proc/meminfo').read_text().splitlines())
    cgroup = Path('/sys/fs/cgroup')
    stats = dict((k, int(v)) for k,v in (line.split() for line in (cgroup/'memory.stat').read_text().splitlines()))
    maximum = (cgroup/'memory.max').read_text().strip()
    current = int((cgroup/'memory.current').read_text())
    events = dict((k, int(v)) for k,v in (line.split() for line in (cgroup/'memory.events').read_text().splitlines()))
    progress_path = root/'progress.json'
    progress = json.loads(progress_path.read_text()) if progress_path.exists() else {}
    config = json.loads((root/'config.json').read_text())
    identity_path = root/'run-started.json'
    identity = json.loads(identity_path.read_text()) if identity_path.exists() else None
    identity_matches = None
    if identity:
        try:
            fields = Path(f'/proc/{identity["pid"]}/stat').read_text().rsplit(')',1)[1].split()
            identity_matches = (fields[0] != 'Z' and fields[19] == identity['start_ticks']
                and Path('/proc/sys/kernel/random/boot_id').read_text().strip() == identity['boot_id'])
        except (FileNotFoundError, ProcessLookupError):
            identity_matches = False
    active = []
    for slot, row in progress.get('slots', {}).items():
        if row.get('state') == 'running':
            active.append({k:row.get(k) for k in ('slot','tool','symbol','pid','start_ticks','cli_pid',
                'cpus','rss_bytes','peak_rss_bytes','elapsed_seconds','updated_at')})
    return dict(at_kst=datetime.datetime.now(datetime.timezone(datetime.timedelta(hours=9))).isoformat(),
        monotonic_seconds=time.monotonic(), observer_pid=os.getpid(), observer_cpus=sorted(os.sched_getaffinity(0)),
        run_state=progress.get('state','not_started'), progress_updated_at=progress.get('updated_at'),
        completed=progress.get('completed',0), total=progress.get('total',len(config['symbols'])*6),
        supervisor_pid=progress.get('supervisor_pid'), active=active,
        supervisor_identity_matches=identity_matches,
        host_available_bytes=int(memory['MemAvailable'].split()[0])*1024,
        cgroup_max_bytes=None if maximum == 'max' else int(maximum),
        cgroup_current_bytes=current, inactive_file_bytes=stats.get('inactive_file',0),
        slab_reclaimable_bytes=stats.get('slab_reclaimable',0), cgroup_events=events,
        cgroup_working_estimate_bytes=max(0,current-stats.get('inactive_file',0)-stats.get('slab_reclaimable',0)),
        disk_free_bytes=shutil.disk_usage(root).free, host_loadavg=os.getloadavg(),
        limitations='Shared-host/cgroup values and cumulative OOM counters include unrelated work; slot RSS is sampled and may double-count shared pages.')


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('run',type=Path)
    parser.add_argument('output',type=Path)
    parser.add_argument('--once',action='store_true')
    parser.add_argument('--interval',type=float,default=30)
    args=parser.parse_args()
    root=args.run.resolve()
    assert args.interval > 0
    args.output.parent.mkdir(parents=True,exist_ok=True)
    os.sched_setaffinity(0,json.loads((root/'config.json').read_text())['monitor_cpus'])
    # Exclusive creation prevents accidental reuse/merging of observation streams.
    with args.output.open('x',buffering=1) as stream:
        while True:
            row=snapshot(root)
            stream.write(json.dumps(row,ensure_ascii=False)+'\n')
            if args.once or row['run_state'] in ('complete','stopped','error'):
                return
            if row['supervisor_identity_matches'] is False:
                stream.write(json.dumps(dict(at_kst=row['at_kst'],event='supervisor_identity_absent'))+'\n')
                return
            time.sleep(args.interval)


if __name__ == '__main__':
    main()
