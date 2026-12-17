#!/usr/bin/env python3
"""Record a fresh integrated build, tests and declaration/pipeline inventory."""
import datetime
import hashlib
import json
from pathlib import Path
import subprocess

ROOT = Path(__file__).resolve().parents[3]
OUT = ROOT / 'paper/evidence/2026-12-15-builtin-rule-contract-review/integration'

def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()

def sources():
    paths = [p for parent in ['spectec/lib', 'spectec/targets', 'spectec/bin', 'spectec/test/rewrite']
                   for p in (ROOT / parent).rglob('*') if p.is_file()]
    paths += [ROOT / name for name in ['dune-project', 'dune-workspace', 'dune'] if (ROOT / name).is_file()]
    paths = sorted(paths)
    return [dict(path=str(p.relative_to(ROOT)), sha256=sha(p)) for p in paths]

def main():
    result = dict(state='running', started_at=datetime.datetime.now(datetime.timezone.utc).isoformat(),
                  production_sources=sources(), commands=[])
    def save():
        (OUT / 'verification.json').write_text(json.dumps(result, indent=2) + '\n')
    def run(name, command):
        print(name, flush=True)
        log = OUT / (name + '.log')
        with log.open('w') as stream:
            rc = subprocess.run(command, cwd=ROOT, stdout=stream, stderr=subprocess.STDOUT).returncode
        result['commands'].append(dict(name=name, command=command, exit_code=rc,
                                       log=str(log.relative_to(ROOT)), sha256=sha(log)))
        save()
        if rc:
            raise RuntimeError(f'{name} failed: {rc}; see {log}')
    save()
    try:
        build = ['opam', 'exec', '--switch=spectecx', '--', 'dune', 'build', '@install', 'spectec/bin/main.exe']
        result['build_command'] = build
        run('build', build)
        result['binary_sha256'] = sha(ROOT / '_build/default/spectec/bin/main.exe')
        run('rewrite-suite', ['opam', 'exec', '--switch=spectecx', '--', 'dune', 'test', '--force', 'spectec/test/rewrite'])
        run('paper-tests', ['python3', '-m', 'unittest', 'discover', '-s', 'paper/scripts', '-p', 'test_*.py'])
        run('diff-check', ['git', 'diff', '--check'])
        run('inventory-build', ['opam', 'exec', '--switch=spectecx', '--', 'env',
            'OCAMLPATH=' + str(ROOT / '_build/install/default/lib'), 'ocamlfind', 'ocamlopt',
            '-linkpkg', '-package', 'spectec,spectec.rewrite,spectec-target-p4.builtins',
            '-o', str(OUT / 'inventory.exe'), str(OUT / 'inventory.ml')])
        command = [str(OUT / 'inventory.exe'), 'spectec/specs/p4',
                   'spectec/test/rewrite/builtin-numbers.spectec', str(OUT / 'split-anchor.spectec')]
        print('inventory', flush=True)
        with (OUT / 'builtin-inventory.tsv').open('w') as stdout, (OUT / 'inventory.log').open('w') as stderr:
            rc = subprocess.run(command, cwd=ROOT, stdout=stdout, stderr=stderr).returncode
        result['commands'].append(dict(name='inventory', command=command, exit_code=rc,
            output_sha256=sha(OUT / 'builtin-inventory.tsv'), log_sha256=sha(OUT / 'inventory.log')))
        assert rc == 0, 'Inventory or compiled anchor checks failed'
        assert sources() == result['production_sources'], 'Production sources changed during validation'
        assert sha(ROOT / '_build/default/spectec/bin/main.exe') == result['binary_sha256']
        result['state'] = 'passed'
    except BaseException as error:
        result.update(state='failed', error=str(error))
        raise
    finally:
        result['finished_at'] = datetime.datetime.now(datetime.timezone.utc).isoformat()
        save()

if __name__ == '__main__':
    main()
