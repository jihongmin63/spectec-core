#!/usr/bin/env python3
"""Freeze a fresh pilot or full run; never restart or merge measurements."""
import argparse
import copy
import datetime
import hashlib
import json
from pathlib import Path
import shutil
import sys

REPO = Path('/root/spectec-core')
BASE = REPO / 'sweeps/termination-pre-fix-20261208'
DOC = REPO / 'docs/research/2026-12-08-pre-fix-termination'
KST = datetime.timezone(datetime.timedelta(hours=9))


def write(path, obj):
    path.write_text(json.dumps(obj, ensure_ascii=False, indent=2) + '\n')


def sha(path):
    with path.open('rb') as f:
        return hashlib.file_digest(f, 'sha256').hexdigest()


def prepare(root, symbols):
    assert not any((root / n).exists() for n in
                   ('config.json', 'manifest.json', 'run-started.json', 'results.tsv'))
    root.mkdir(parents=True, exist_ok=True)
    if root != BASE:
        shutil.copytree(BASE / 'driver', root / 'driver', ignore=shutil.ignore_patterns('__pycache__'))
        for name in ('inputs.json', 'tool-config.json'):
            shutil.copyfile(BASE / name, root / name)
    inputs = json.loads((root / 'inputs.json').read_text())
    assert len(symbols) == len(set(symbols)) and set(symbols) <= set(inputs)
    (root / 'symbols.tsv').write_text(''.join(f'{s}\t{inputs[s]["ctrs_rules"]}\n' for s in symbols))
    previous = json.loads((REPO / 'sweeps/termination-full-30m-20261125-153402/config.json').read_text())
    config = copy.deepcopy(previous)
    config.update(symbols=symbols, deadline_epoch=None, monitor_cpus=[14, 15, 30, 31],
                  started_at=datetime.datetime.now(KST).isoformat(), max_infra_retries=3,
                  disk_guard=dict(admit_bytes=30*2**30, stop_bytes=10*2**30))
    config.pop('max_job_restarts', None)
    config['tools'] = {t: dict(command=[sys.executable, '-B', str(root/'driver/job_adapter.py'),
        '--run-root', str(root), '--tool', t, '--timeout', '1800', '--all'],
        environment=dict(TZ='Asia/Seoul', PYTHONDONTWRITEBYTECODE='1'), cwd=str(REPO))
        for t in previous['tools']}
    write(root / 'config.json', config)
    paths = set()
    # Every original archive file is fixed, including full spec and all source components.
    integrity = json.loads((DOC / 'source-integrity.json').read_text())
    for source in integrity['sources']:
        paths.update(REPO / source['source_directory'] / f['path'] for f in source['files'])
    for tree in (BASE/'inputs', BASE/'tools', BASE/'runtime', root/'driver'):
        paths.update(p for p in tree.rglob('*') if p.is_file() and '__pycache__' not in p.parts)
    for source in ('candidate-8b5bb4d5', 'fixed-87ec9d37'):
        d = BASE/source/'spectec'
        paths.add(d/'_build/default/bin/main.exe')
        paths.add(d/'_build/default/replay_witness/main.exe')
        paths.update(p for p in (d/'replay_witness').rglob('*') if p.is_file())
    d = BASE/'candidate-8b5bb4d5/spectec'
    paths.add(d/'_build/default/replay_export/export_main.exe')
    paths.update(p for p in (d/'replay_export').rglob('*') if p.is_file())
    for name in ('config.json', 'symbols.tsv', 'inputs.json', 'tool-config.json'):
        paths.add(root/name)
    for name in ('export-index.tsv', 'runtime-identity.json', 'shared-libraries.json'):
        paths.add(BASE/name)
    paths.update(Path(x['path']) for x in json.loads((BASE/'shared-libraries.json').read_text())['libraries'])
    paths.update((Path(sys.executable).resolve(), Path('/bin/bash').resolve(), Path(__file__).resolve()))
    files = [dict(path=str(p), sha256=sha(p), bytes=p.stat().st_size) for p in sorted(paths)]
    write(root/'manifest.json', dict(schema='pre-fix-termination-v1',
        created_at_kst=datetime.datetime.now(KST).isoformat(),
        role='main' if root == BASE else 'pilot-separate-from-main',
        historical_revision='8b5bb4d5b965340b2e7b9b9ee3c749b2292ac586',
        fixed_revision='87ec9d376ae74dd23e4cc79ac8f407e92c16a768',
        formatter_revision='569018731c6a22919237baf57bbfb4f460816421',
        definitions=len(symbols), jobs=len(symbols)*6, budget_seconds=1800,
        translation='Historical structural analysis pipeline and unraveling; current formatter only',
        discovery_status='Retrospective replay; exact first-discovery revision remains unknown',
        files=files))
    print(json.dumps(dict(root=str(root), definitions=len(symbols), jobs=len(symbols)*6,
        manifest_files=len(files), manifest_sha256=sha(root/'manifest.json'))))


if __name__ == '__main__':
    p = argparse.ArgumentParser()
    p.add_argument('run', choices=['small', 'moderate', 'full'])
    args = p.parse_args()
    inputs = json.loads((BASE/'inputs.json').read_text())
    roots = {'small': ['$annotationList_of_parameterIR'], 'moderate': ['$bin_plus'], 'full': list(inputs)}
    prepare(BASE if args.run == 'full' else BASE/'preflight'/('pilot-'+args.run), roots[args.run])
