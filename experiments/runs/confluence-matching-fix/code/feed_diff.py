#!/usr/bin/env python3
"""Which confluence jobs does a new translator change? Compare MFE feeds byte for byte.

For every job (group of symbols with one analysis slice) the verdict on record came
from one MFE feed, kept by capture_mfe.py as attempt-*/proofs/<pid>/input.maude:
  - the 112 symbols whose slices 69145b19 changed: the 12/12 remeasure (REMEASURE),
  - every other symbol: the 12/10 direct-CRC sweep (SWEEP), in its groups minus those 112.
Here the new binary is asked for the same jobs with capture_mfe.py standing in for
Maude and /bin/true as the "real" Maude, so only the feed is produced (the CLI then
records ERROR; that row is discarded). A job must be measured again exactly when its
new feed differs from the recorded one. Both run directories are only read.
"""
import argparse
import concurrent.futures
import csv
import hashlib
import json
import os
from pathlib import Path
import queue
import shutil
import subprocess
import sys


def recorded(run):
    """rep -> (members, verdict, feed path) for a confluence run directory."""
    config = json.loads((run/'config.json').read_text())
    groups = json.loads((run/'groups.json').read_text())
    out = {}
    for index, rep in enumerate(config['symbols']):
        result = json.loads((run/f'tools/mfe/jobs/{index:04d}/result.json').read_text())
        feeds = sorted((run/result['attempt']/'proofs').glob('*/input.maude'))
        # A RESOURCE_LIMIT attempt may have been stopped before any feed; fall back to any attempt.
        if not feeds:
            feeds = sorted((run/f'tools/mfe/jobs/{index:04d}').glob('attempt-*/proofs/*/input.maude'))
        out[rep] = (groups[rep], result['verdict'], feeds[0] if feeds else None)
    return out


def sha(path):
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('--sweep', type=Path, required=True)
    p.add_argument('--remeasure', type=Path, required=True)
    p.add_argument('--binary', type=Path, required=True)
    p.add_argument('--capture', type=Path, required=True, help='capture_mfe.py')
    p.add_argument('--mfe-dir', type=Path, required=True)
    p.add_argument('--cpus', default='6,7,14,15,22,23')
    p.add_argument('out', type=Path, help='new directory')
    a = p.parse_args()
    a.binary, a.capture, a.out = a.binary.resolve(), a.capture.resolve(), a.out.resolve()
    sweep, remeasure = recorded(a.sweep), recorded(a.remeasure)
    changed112 = {m for members, _, _ in remeasure.values() for m in members}
    assert len(changed112) == 112
    jobs = []  # (members, source, verdict, feed)
    for rep, (members, verdict, feed) in sweep.items():
        kept = [m for m in members if m not in changed112]
        if kept:
            jobs.append((kept, 'sweep' if kept == members else 'sweep-split', verdict, feed))
    for rep, (members, verdict, feed) in remeasure.items():
        jobs.append((members, 'remeasure', verdict, feed))
    assert sorted(m for j in jobs for m in j[0]) == sorted(m for g, _, _ in sweep.values() for m in g)
    command = json.loads((a.remeasure/'config.json').read_text())['tools']['mfe']['command']
    specs = command[command.index('--all')+1:]
    a.out.mkdir(parents=True)
    (a.out/'feeds').mkdir()
    cpus = queue.Queue()
    for c in a.cpus.split(','):
        cpus.put(c)

    def emit(i, job):
        members = job[0]
        work = a.out/'work'/f'{i:04d}'
        work.mkdir(parents=True)
        env = dict(os.environ, SPECTEC_MAUDE_BIN=str(a.capture), MFE_REAL_MAUDE='/bin/true',
                   MFE_CAPTURE_DIR=str(work/'cap'), SPECTEC_MFE_DIR=str(a.mfe_dir), TZ='Asia/Seoul')
        cpu = cpus.get()
        try:
            args = ['taskset', '-c', cpu, 'nice', '-n', '19', str(a.binary), 'verify', 'confluence',
                    '--color', 'never', '--timeout', '5', '--out', str(work/'out.tsv')]
            for m in members:
                args += ['--symbol', m]
            subprocess.run(args + specs, env=env, stdin=subprocess.DEVNULL,
                           stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, cwd=work)
        finally:
            cpus.put(cpu)
        feeds = sorted((work/'cap').glob('*/input.maude'))
        assert len(feeds) == 1, (members, feeds)
        return feeds[0]

    rows = []
    with concurrent.futures.ThreadPoolExecutor(len(a.cpus.split(','))) as pool:
        new = list(pool.map(lambda ij: emit(*ij), enumerate(jobs)))
    for i, ((members, source, verdict, feed), new_feed) in enumerate(zip(jobs, new)):
        new_sha = sha(new_feed)
        old_sha = sha(feed) if feed else '-'
        changed = new_sha != old_sha
        if changed:
            shutil.copy2(new_feed, a.out/'feeds'/f'{i:04d}.maude')
        rows.append(dict(job=i, representative=members[0], members=len(members), source=source,
                         recorded_verdict=verdict, recorded_feed=str(feed) if feed else '-',
                         recorded_sha256=old_sha, new_sha256=new_sha, changed='yes' if changed else 'no',
                         symbols=','.join(members)))
    shutil.rmtree(a.out/'work')
    with (a.out/'feeds.tsv').open('w', newline='') as stream:
        w = csv.DictWriter(stream, fieldnames=list(rows[0]), delimiter='\t', lineterminator='\n')
        w.writeheader()
        w.writerows(rows)
    from collections import Counter
    print(len(rows), 'jobs;', Counter((r['source'], r['changed']) for r in rows))
    print('changed by recorded verdict:', Counter(r['recorded_verdict'] for r in rows if r['changed'] == 'yes'))


if __name__ == '__main__':
    sys.exit(main())
