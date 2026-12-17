#!/usr/bin/env python3
"""Wait for the frozen queues, then merge results and build the revised paper."""
import datetime as dt
import hashlib
import json
from pathlib import Path
import subprocess
import sys
import time
import traceback

ROOT = Path(__file__).resolve().parents[3]
BASE = ROOT / 'sweeps/builtin-rules-20261215'
EVIDENCE = ROOT / 'paper/evidence/2026-12-15-builtin-rule-contract-review'
DATA = ROOT / 'paper/data/evaluation-2026-12-15-builtin-rules'


def stamp():
    return dt.datetime.now(dt.timezone.utc).isoformat()


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def main():
    record_path = BASE / 'publication-progress.json'
    if record_path.exists():
        raise SystemExit('Refusing to overwrite an existing publication record')
    state = dict(state='waiting_measurements', started_at=stamp(), commands=[])

    def save():
        state['updated_at'] = stamp()
        temporary = record_path.with_suffix('.json.tmp')
        temporary.write_text(json.dumps(state, indent=2) + '\n')
        temporary.replace(record_path)

    def command(name, args, cwd=ROOT):
        log_path = EVIDENCE / 'publication' / f'{name}.log'
        log_path.parent.mkdir(exist_ok=True)
        row = dict(name=name, command=args, cwd=str(cwd), started_at=stamp(),
                   log=str(log_path.relative_to(ROOT)))
        state['commands'].append(row)
        save()
        with log_path.open('x') as log:
            result = subprocess.run(args, cwd=cwd, stdout=log, stderr=subprocess.STDOUT)
        row.update(exit_code=result.returncode, finished_at=stamp(), log_sha256=sha(log_path))
        save()
        if result.returncode:
            raise RuntimeError(f'{name} failed; see {log_path}')

    save()
    try:
        while True:
            driver = BASE / 'measurement-driver.json'
            if driver.exists():
                measurement = json.loads(driver.read_text())
                if measurement['state'] == 'complete':
                    break
                if measurement['state'] == 'incomplete':
                    raise RuntimeError('Measurement queues incomplete; no publication performed')
            time.sleep(30)
        ready = BASE / 'publication-ready.json'
        if not ready.exists():
            raise RuntimeError('Publication preparation is not marked ready')
        for item in json.loads(ready.read_text())['files']:
            assert sha(ROOT / item['path']) == item['sha256'], item['path']
        assert not DATA.exists(), 'Refusing to overwrite a merged snapshot'
        assert not (ROOT / 'paper/build-builtin-rules-20261215/main.pdf').exists()
        state['state'] = 'publishing'
        save()
        command('assemble', [sys.executable, 'paper/scripts/assemble_builtin_evaluation.py'])
        command('paper', ['make', 'all'], ROOT / 'paper')
        original = json.loads((EVIDENCE / 'start-tracked-files.json').read_text())
        protected = [r for r in original if r['path'].startswith(('paper/data/', 'paper/evidence/'))]
        changed = [r['path'] for r in protected if sha(ROOT / r['path']) != r['sha256']]
        assert not changed, changed
        ready_data = json.loads(ready.read_text())
        for item in ready_data.get('protected_pdfs', []):
            assert sha(ROOT / item['path']) == item['sha256'], item['path']
        pdf = ROOT / 'paper/build-builtin-rules-20261215/main.pdf'
        state.update(state='complete', finished_at=stamp(),
                     dataset=str(DATA.relative_to(ROOT)),
                     pdf=str(pdf.relative_to(ROOT)), pdf_sha256=sha(pdf),
                     protected_original_files=len(protected),
                     dataset_files=[dict(path=str(p.relative_to(ROOT)), sha256=sha(p))
                                    for p in sorted(DATA.rglob('*')) if p.is_file()])
        save()
        (EVIDENCE / 'publication' / 'result.json').write_text(json.dumps(state, indent=2) + '\n')
        report_path = EVIDENCE / 'report.md'
        report_path.write_text(report_path.read_text().replace(
            'Measurement is in progress; no new termination or confluence totals are claimed here yet.',
            'Measurement and publication are complete; the linked dataset and generated manuscript record the new totals.'))
        with report_path.open('a') as report:
            report.write('\n## Completed measurement publication\n\n'
                         'Both frozen measurement queues completed. Their results were merged '
                         'into `paper/data/evaluation-2026-12-15-builtin-rules/`; the revised '
                         'PDF is `paper/build-builtin-rules-20261215/main.pdf`. '
                         'See [publication/result.json](publication/result.json) for exact '
                         'commands, exit codes, output hashes and preservation checks. '
                         'Checker failures and inconclusive outcomes remain in the dataset.\n')
        return 0
    except BaseException as error:
        state.update(state='failed', error=repr(error), finished_at=stamp())
        save()
        traceback.print_exc()
        return 1


if __name__ == '__main__':
    raise SystemExit(main())
