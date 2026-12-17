#!/usr/bin/env python3
"""Freeze the reviewed build and ordered inputs, ready for a tmux export."""
import datetime
import hashlib
import json
from pathlib import Path
import shutil
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parents[3]
BASE = ROOT / 'sweeps/builtin-rules-20261215'
PRE = BASE / 'prepatch'
POST = BASE / 'postpatch'
E = ROOT / 'paper/evidence/2026-12-15-builtin-rule-contract-review'

def sha(p):
    return hashlib.sha256(p.read_bytes()).hexdigest()

def dump(p, value):
    p.write_text(json.dumps(value, indent=2) + '\n')

def main():
    assert not POST.exists(), 'Never overwrite a frozen export'
    verified = json.loads((E / 'integration/verification.json').read_text())
    assert verified['state'] == 'passed'
    for record in verified['production_sources']:
        assert sha(ROOT / record['path']) == record['sha256'], record['path']
    binary = ROOT / '_build/default/spectec/bin/main.exe'
    assert sha(binary) == verified['binary_sha256']
    original_specs = json.loads((PRE / 'spec-order.json').read_text())
    for p in original_specs:
        relative = Path(p).relative_to(PRE / 'spec')
        assert sha(ROOT / 'spectec/specs/p4' / relative) == sha(Path(p))
    # Build every artifact beside the final destination. A failed compile must
    # leave no partial postpatch tree that blocks a corrected retry.
    with tempfile.TemporaryDirectory(prefix='.postpatch-stage-', dir=BASE) as tmp:
      stage = Path(tmp)
      stage.chmod(PRE.stat().st_mode & 0o777)
      (stage / 'bin').mkdir(); (stage / 'slices').mkdir()
      shutil.copy2(binary, stage / 'bin/spectec')
      assert sha(stage / 'bin/spectec') == verified['binary_sha256']
      shutil.copytree(PRE / 'spec', stage / 'spec')
      for name in ['scope.json', 'symbols.txt', 'definitions.tsv']:
          shutil.copy2(PRE / name, stage / name)
      specs = [str(POST / 'spec' / Path(p).relative_to(PRE / 'spec')) for p in original_specs]
      dump(stage / 'spec-order.json', specs)
      (stage / 'spec-order.txt').write_text('\n'.join(specs) + '\n')
      shutil.copy2(E / 'integration/verification.json', stage / 'implementation-verification.json')
      for record in verified['production_sources']:
          target = stage / 'source' / record['path']
          target.parent.mkdir(parents=True, exist_ok=True)
          shutil.copy2(ROOT / record['path'], target)
          assert sha(target) == record['sha256'], record['path']
      exporter = BASE / 'code/export_all_post.ml'
      exporter_sha256 = sha(exporter)
      shutil.copy2(exporter, stage / 'export_all_post.ml')
      assert sha(stage / 'export_all_post.ml') == exporter_sha256
      command = ['opam', 'exec', '--switch=spectecx', '--', 'env',
          'OCAMLPATH=' + str(ROOT / '_build/install/default/lib'),
          'ocamlfind', 'ocamlopt', '-linkpkg', '-package', 'spectec,spectec.rewrite',
          '-o', 'bin/export-all', 'export_all_post.ml']
      with (stage / 'exporter-build.log').open('w') as log:
          subprocess.run(command, cwd=stage, stdout=log, stderr=subprocess.STDOUT, check=True)
      (stage / 'source.patch').write_bytes(subprocess.check_output(['git', 'diff', '--binary'], cwd=ROOT))
      # Catch edits during the link and ensure the verified executable remains
      # the one copied into this frozen tree.
      assert sha(binary) == verified['binary_sha256']
      assert sha(exporter) == exporter_sha256
      for record in verified['production_sources']:
          assert sha(ROOT / record['path']) == record['sha256'], record['path']
      shell = '''#!/bin/bash
set -uo pipefail
cd /root/spectec-core
out=sweeps/builtin-rules-20261215/postpatch
"$out/bin/export-all" "$out/spec-order.txt" "$out/symbols.txt" "$out/slices" > "$out/export.tsv" 2> "$out/export.log"
rc=$?
printf '%s\\n' "$rc" > "$out/export.status"
exit "$rc"
'''
      (stage / 'run-export.sh').write_text(shell)
      files = sorted(p for p in stage.rglob('*') if p.is_file())
      dump(stage / 'manifest.json', dict(
          head=subprocess.check_output(['git', 'rev-parse', 'HEAD'], cwd=ROOT, text=True).strip(),
          dirty=True, frozen_utc=datetime.datetime.now(datetime.timezone.utc).isoformat(),
          built_command=verified['build_command'], exporter_build_command=command,
          exporter_build_cwd=str(POST),
          files=[dict(path=str((POST / p.relative_to(stage)).relative_to(ROOT)), sha256=sha(p))
                 for p in files]))
      assert not POST.exists(), 'Never overwrite a frozen export'
      stage.rename(POST)
    print('Frozen:', POST)

if __name__ == '__main__':
    main()
