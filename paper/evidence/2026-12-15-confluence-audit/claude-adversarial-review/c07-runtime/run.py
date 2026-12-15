import hashlib
import json
import pathlib
import subprocess
import time

out = pathlib.Path(__file__).resolve().parent
root = out.parents[4]
harness = root / 'paper/evidence/2026-12-15-confluence-audit/runtime/harness/run.exe'
wrappers = [
    'Audit_replace_valid', 'Audit_replace_empty_match',
    'Audit_replace_empty_mismatch', 'Audit_except_valid',
    'Audit_except_empty_match', 'Audit_prime_valid',
    'Audit_prime_empty', 'Audit_except_prime_valid',
    'Audit_except_prime_empty',
]
rows = []
for mode in ('IL', 'SL'):
    for wrapper in wrappers:
        label = f'{wrapper}-{mode}'
        log = out / (label + '.log')
        cmd = [str(harness), str(root / 'spectec/specs/p4'),
               str(out / 'replace-text.spectec'), wrapper, mode, 'all', 'true']
        start = time.monotonic()
        with log.open('w') as f:
            try:
                code = subprocess.run(cmd, cwd=root, stdout=f,
                                      stderr=subprocess.STDOUT, timeout=90).returncode
            except subprocess.TimeoutExpired:
                code = 'TIMEOUT'
        body = log.read_text()
        row = dict(label=label, mode=mode, wrapper=wrapper, exit_code=code,
                   seconds=round(time.monotonic() - start, 3),
                   log=log.name, log_sha256=hashlib.sha256(log.read_bytes()).hexdigest(),
                   result_lines=[line for line in body.splitlines()
                                 if line.startswith(('RESULT', 'HARNESS_ERROR', 'INPUT_CHECKS'))])
        rows.append(row)
        (out / 'results.json').write_text(json.dumps(rows, indent=2) + '\n')
        print(json.dumps(row), flush=True)
