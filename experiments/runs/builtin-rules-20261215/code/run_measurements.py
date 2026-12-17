#!/usr/bin/env python3
"""Run the two frozen measurement queues sequentially and retain driver status."""
import datetime as dt
import json
from pathlib import Path
import subprocess
import sys

ROOT = Path(__file__).resolve().parents[3]
BASE = ROOT / 'sweeps/builtin-rules-20261215'


def stamp():
    return dt.datetime.now(dt.timezone.utc).isoformat()


def main():
    status_path = BASE / 'measurement-driver.json'
    if status_path.exists():
        raise SystemExit('Refusing to replace an existing measurement driver record')
    for mode in ('termination', 'confluence'):
        assert (BASE / mode / 'manifest.json').is_file()
        assert not (BASE / mode / 'progress.json').exists()
    state = dict(state='running', started_at=stamp(), runs=[])

    def save():
        temporary = status_path.with_suffix('.json.tmp')
        temporary.write_text(json.dumps(state, indent=2) + '\n')
        temporary.replace(status_path)

    save()
    for mode in ('termination', 'confluence'):
        run = BASE / mode
        command = [sys.executable, str(run / 'code/termination_full.py'), str(run)]
        record = dict(mode=mode, command=command, started_at=stamp(), state='running')
        state['runs'].append(record)
        save()
        with (run / 'driver.log').open('x') as log:
            result = subprocess.run(command, cwd=ROOT, stdout=log, stderr=subprocess.STDOUT)
        progress = json.loads((run / 'progress.json').read_text()) if (run / 'progress.json').exists() else {}
        record.update(returncode=result.returncode, finished_at=stamp(),
                      state=progress.get('state', 'missing_progress'),
                      completed=progress.get('completed'), total=progress.get('total'))
        save()
    state.update(state='complete' if all(r['state'] == 'complete' and r['returncode'] == 0
                                       for r in state['runs']) else 'incomplete',
                 finished_at=stamp())
    save()
    return 0 if state['state'] == 'complete' else 1


if __name__ == '__main__':
    raise SystemExit(main())
