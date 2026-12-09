#!/usr/bin/env python3
"""Freeze the main matrix only after the separate revised pilot is audited.

This adds post-pilot provenance without changing any frozen pilot artifact.
It prepares files only; launching the supervisor remains a separate action.
"""
import datetime
import json
from pathlib import Path
import subprocess
import sys

import prepare_run as common


def read(path):
    return json.loads(path.read_text())


def main():
    base, doc = common.BASE, common.DOC
    pilot = base / 'preflight/pilot-revised-v2'
    audit = doc / 'pilot-revised-v2-audit'
    assessment_path = doc / 'main-preflight-assessment.json'
    assessment = read(assessment_path)
    assert assessment['ready_for_main'] is True
    assert assessment['pilot_manifest_sha256'] == common.sha(pilot / 'manifest.json')
    assert assessment['pilot_results_sha256'] == common.sha(pilot / 'results.tsv')
    assert assessment['pilot_audit_sha256'] == common.sha(audit / 'summary.json')
    assert read(pilot / 'progress.json')['state'] == 'complete'
    checked = read(audit / 'summary.json')
    assert checked['definitions'] == 3 and checked['final_rows'] == 18
    assert checked['run'] == str(pilot)
    assert checked['manifest_sha256'] == common.sha(pilot / 'manifest.json')
    assert checked['results_sha256'] == common.sha(pilot / 'results.tsv')
    assert checked['auditor_sha256'] == common.sha(doc / 'audit_run.py')
    assert checked['selections']['known_cycle_with_yes'] == 0
    bad = {'ERROR', 'INFRA_ERROR', 'RESOURCE_LIMIT', 'HARNESS_TIMEOUT'}
    assert not any(count for verdicts in checked['per_tool'].values()
                   for verdict, count in verdicts.items() if verdict in bad)
    assert not any((base / name).exists() for name in
                   ('config.json', 'manifest.json', 'run-started.json', 'results.tsv'))
    assert (doc / 'claim-evidence-review').is_dir()

    subprocess.run([sys.executable, '-B', str(doc / 'prepare_run_v2.py'), 'full'],
                   check=True)
    manifest = read(base / 'manifest.json')
    paths = {Path(row['path']) for row in manifest['files']}
    extra = {Path(__file__).resolve(), assessment_path, doc / 'audit_run.py',
             doc / 'test_audit_run.py', doc / 'observe_resources.py',
             base / 'checker-versions.json',
             pilot / 'manifest.json', pilot / 'results.tsv'}
    for directory in ('source-map', 'claim-evidence-review', 'pilot-revised-v2-audit', 'audit-review'):
        extra.update(path for path in (doc / directory).rglob('*')
                     if path.is_file() and '__pycache__' not in path.parts)
    harness = base / 'candidate-8b5bb4d5/spectec'
    extra.add(harness / '_build/default/replay_audit/source_map.exe')
    extra.update(path for path in (harness / 'replay_audit').rglob('*') if path.is_file())
    for path in sorted(extra - paths):
        manifest['files'].append(dict(path=str(path), sha256=common.sha(path),
                                     bytes=path.stat().st_size))
    manifest['files'].sort(key=lambda row: row['path'])
    manifest['main_preflight'] = dict(
        assessment=str(assessment_path), assessment_sha256=common.sha(assessment_path),
        pilot=str(pilot), audit=str(audit),
        pilot_manifest_sha256=common.sha(pilot / 'manifest.json'),
        pilot_results_sha256=common.sha(pilot / 'results.tsv'))
    manifest['notes'].append(
        'Main matrix has 650 definitions and 3900 fresh jobs; pilot rows are provenance only.')
    manifest['notes'].append(
        'Source locations and claim-evidence review are frozen; manual result-population audit remains future work.')
    common.write(base / 'manifest.json', manifest)
    common.write(base / 'launch-ready.json', dict(
        prepared_at_kst=datetime.datetime.now(common.KST).isoformat(),
        manifest_sha256=common.sha(base / 'manifest.json'),
        definitions=650, jobs=3900, supervisor_started=False))
    print(json.dumps(dict(root=str(base), files=len(manifest['files']),
                         manifest_sha256=common.sha(base / 'manifest.json'))))


if __name__ == '__main__':
    main()
