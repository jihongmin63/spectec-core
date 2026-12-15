#!/usr/bin/env python3
"""Prepare a confluence run and supervise it now, without waiting on a termination run.

confluence_launch.py `start` waits until its --source termination run has ended. Here the
source is a prepared, never-started 112-symbol termination run directory (it only lends the
binary, spec, symbol list and slot policy), so this does what `start` does after its wait:
`prepare` (slice digests and groups, plan.json), then config.json = plan + start time and a
7-day deadline, launch.json, a README line, and the termination_full.py supervisor, whose exit
code it returns. --no-start stops after prepare (used for the dry run).
"""
import argparse
import datetime as dt
import json
from pathlib import Path
import subprocess
import sys
import time

p = argparse.ArgumentParser(description=__doc__)
p.add_argument('run', type=Path)
p.add_argument('--source', type=Path, required=True)
p.add_argument('--harness', type=Path, required=True, help='frozen eval/sweeps copy')
p.add_argument('--binary', type=Path, required=True)
p.add_argument('--maude-bin', type=Path, required=True)
p.add_argument('--mfe-dir', type=Path, required=True)
p.add_argument('--note', default='')
p.add_argument('--no-start', action='store_true')
a = p.parse_args()

sys.path.insert(0, str(a.harness.resolve()))
import confluence_launch as cl  # noqa: E402
from termination_monitor import atomic_write, stamp  # noqa: E402

run, source = a.run.resolve(), a.source.resolve()
groups = cl.prepare(source, run, [30, 31], normalize=False, binary=a.binary,
                    maude_bin=a.maude_bin, mfe_dir=a.mfe_dir)
print(f'{len(groups)} jobs for {sum(map(len, groups.values()))} symbols', flush=True)
if a.no_start:
    sys.exit(0)
config = json.loads((run/'plan.json').read_text())
config.update(started_at=stamp(), deadline_epoch=float(int(time.time() + cl.RUN_DAYS*86400)),
              job_rss_limit_bytes=32 * 2**30)
if 'status_limits' in config:
    config['status_limits'] += '; 작업당 RSS 상한 32GiB'
cl.write_json(run/'config.json', config)
kst = dt.timezone(dt.timedelta(hours=9))
deadline = dt.datetime.fromtimestamp(config['deadline_epoch'], kst).isoformat()
supervisor = [sys.executable, '-B', str(run/'code/termination_full.py'), str(run)]
child = subprocess.Popen(supervisor, stdin=subprocess.DEVNULL)
cl.write_json(run/'launch.json', dict(pid=child.pid, started_at=config['started_at'], deadline_at=deadline,
                                      command=supervisor, source_run=str(source)))
with (run/'README.txt').open('a') as readme:
    readme.write(f"\n[{config['started_at']}] {a.note} 마감 {deadline}.\n")
sys.exit(child.wait())
