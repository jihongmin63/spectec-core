#!/usr/bin/env python3
"""Copy the records of a termination_full.py-driven run (termination or confluence) into this
branch, leaving the raw outputs on the server.

Kept: every top-level file but the supervisor lock, the record subdirectories (code copies,
replans, resumes, deadline changes, solo re-runs, slot states), and each job's verdict records
(result.json, superseded-*.json, attempt-*/resource-limit.json and interrupted.json), gathered
into jobs.jsonl. Left on the server: spec/ and bin/ (their SHA-256 are in manifest.json) and
the attempt directories (raw.tsv, logs, proofs, MFE input/output). RAW.txt records where they
are, with size and file count. The run directory is only read.
"""
import argparse
import json
import os
from pathlib import Path
import shutil
import subprocess

SKIP_TOP = {'supervisor.lock', 'spec', 'bin', 'tools'}
SKIP_NAMES = {'job.lock', 'worker.lock', 'supervisor.lock', 'tmp'}


def copy_tree(src, dst):
    for root, dirs, files in os.walk(src):
        dirs[:] = [d for d in dirs if d not in SKIP_NAMES]
        rel = Path(root).relative_to(src)
        (dst/rel).mkdir(parents=True, exist_ok=True)
        for name in files:
            if name not in SKIP_NAMES:
                shutil.copy2(Path(root)/name, dst/rel/name)


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('run', type=Path)
    p.add_argument('out', type=Path)
    a = p.parse_args()
    run, out = a.run.resolve(), a.out.resolve()
    out.mkdir(parents=True, exist_ok=False)
    for entry in sorted(run.iterdir()):
        if entry.name in SKIP_TOP:
            continue
        if entry.is_dir():
            copy_tree(entry, out/entry.name)
        else:
            shutil.copy2(entry, out/entry.name)
    records = []
    for job in sorted((run/'tools').glob('*/jobs/*')):
        tool, index = job.parts[-3], job.name
        for path in sorted([*job.glob('result.json'), *job.glob('superseded-*.json'),
                            *job.glob('attempt-*/resource-limit.json'), *job.glob('attempt-*/interrupted.json')]):
            records.append(dict(tool=tool, index=index, file=str(path.relative_to(job)),
                                record=json.loads(path.read_text())))
    with (out/'jobs.jsonl').open('w') as stream:
        for record in records:
            stream.write(json.dumps(record, ensure_ascii=False, sort_keys=True)+'\n')
    size = subprocess.run(['du', '-sb', str(run)], capture_output=True, text=True).stdout.split()[0]
    files = sum(len(f) for _, _, f in os.walk(run))
    (out/'RAW.txt').write_text(
        f'Raw outputs stay on the original server (d8af7f18d0ae): {run}\n'
        f'Run directory: {int(size)/2**30:.2f} GiB, {files} files (at copy time).\n'
        'Not copied: spec/, bin/ (SHA-256 in manifest.json) and tools/<tool>/jobs/<index>/attempt-*/ '
        '(raw.tsv, stdout/stderr, proofs, MFE input/output).\n'
        f'jobs.jsonl: {len(records)} verdict records from tools/<tool>/jobs/<index>/.\n')
    print(out, len(records))


if __name__ == '__main__':
    main()
