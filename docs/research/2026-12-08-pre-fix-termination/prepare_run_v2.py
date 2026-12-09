#!/usr/bin/env python3
"""Fresh revised-driver pilot or main run, including witness/protocol provenance."""
import argparse
import hashlib
import json
from pathlib import Path
import shutil
import prepare_run as previous


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('mode', choices=['pilot', 'full'])
    args = parser.parse_args()
    base, doc = previous.BASE, previous.DOC
    symbols = list(json.loads((base/'inputs.json').read_text())) if args.mode == 'full' else [
        '$annotationList_of_parameterIR', '$strip_prefix_rec', 'Program_ok']
    root = base if args.mode == 'full' else base/'preflight/pilot-revised-v2'
    previous.prepare(root, symbols)
    shutil.copyfile(doc/'README.txt', root/'protocol-snapshot.txt')
    manifest = json.loads((root/'manifest.json').read_text())
    paths = {Path(x['path']) for x in manifest['files']}
    extra = {Path(__file__).resolve(), root/'protocol-snapshot.txt', base/'selected-version.json',
             base/'format-equivalence.json', base/'witness-runtime-libraries.json'}
    extra.update(p for p in (base/'witnesses').rglob('*') if p.is_file())
    extra.update(doc/name for name in ['run_witnesses.py','replay_trs.py','embed_cycles.py','verify_formats.py',
        'source-integrity.json','opam-packages.txt','upstream-status.json','pr-287.json',
        'pr-292.json','pr-293.json','driver-review.json'])
    extra.update(Path(p).resolve() for p in ['/usr/bin/env','/usr/bin/dirname','/bin/sh'])
    extra.update(Path(p['path']) for p in json.loads((base/'witness-runtime-libraries.json').read_text())['libraries'])
    extra.update(p for p in (doc/'report-linkage').rglob('*') if p.is_file())
    for path in sorted(extra-paths):
        manifest['files'].append(dict(path=str(path),sha256=previous.sha(path),bytes=path.stat().st_size))
    manifest['files'].sort(key=lambda x:x['path'])
    manifest['notes'] = [
        'v1 pilot snapshots and interrupted attempts retained separately; no pilot result reused.',
        'v2 driver fixes long-line verdict boundaries and validates frozen control metadata per attempt.',
        'Pilot covers a trivial function, witnessed strip cycle, and largest Program_ok closure.',
        'Cycle embeddings prove whole exported TRS cycles, not entry-root reachability.',
        'No original source files patched; observation/export harnesses are additional files.',
        'All solver budgets 1800 seconds; outer supervisor limit 2400; max six slots and one AProVE.'
    ]
    previous.write(root/'manifest.json', manifest)
    print(json.dumps(dict(root=str(root),files=len(manifest['files']),
        manifest_sha256=previous.sha(root/'manifest.json'))))


if __name__ == '__main__':
    main()
