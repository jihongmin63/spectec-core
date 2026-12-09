#!/usr/bin/env python3
"""Replay call-only probes against two complete historical P4 specifications."""
from pathlib import Path
import datetime as dt
import hashlib
import json
import os
import subprocess
import time
import zoneinfo
BASE = Path(__file__).resolve().parents[3] / 'sweeps/termination-pre-fix-20261208'
OUT = BASE / ('witnesses/bounded-' + dt.datetime.now(zoneinfo.ZoneInfo('Asia/Seoul')).strftime('%Y%m%d-%H%M%S'))
OUT.mkdir(exist_ok=False)
records = []
for name in ('candidate-8b5bb4d5', 'fixed-87ec9d37'):
    src = BASE / name / 'spectec'
    for probe in sorted((BASE/'witnesses/probes').glob('*.spectec')):
        cmd = [str(src/'_build/default/replay_witness/main.exe'), str(src/'specs/p4'), str(probe)]
        stem = name+'-'+probe.stem
        expected = 10 if name.startswith('candidate') and probe.stem in ('bit0','prefix-empty','suffix-empty') else 0
        record = dict(source=name, probe=probe.name, command=cmd, expected_exit=expected,
                      started_at_kst=dt.datetime.now(zoneinfo.ZoneInfo('Asia/Seoul')).isoformat(),
                      probe_sha256=hashlib.sha256(probe.read_bytes()).hexdigest())
        start = time.monotonic()
        with (OUT/(stem+'.stdout')).open('w') as so, (OUT/(stem+'.stderr')).open('w') as se:
            try:
                record['exit'] = subprocess.run(cmd, stdout=so, stderr=se, timeout=10,
                                               env={**os.environ,'TZ':'Asia/Seoul'}).returncode
            except subprocess.TimeoutExpired:
                record['observation'] = 'HARNESS_TIME_LIMIT; not a proof'
        record['wall_seconds'] = time.monotonic()-start
        record['stdout_file'] = stem+'.stdout'
        record['stderr_file'] = stem+'.stderr'
        records.append(record)
        (OUT/'results.json').write_text(json.dumps(records,indent=2)+'\n')
        print(stem,record.get('exit',record.get('observation')),flush=True)
assert all(r.get('exit')==r['expected_exit'] for r in records)
for name in ('candidate-8b5bb4d5','fixed-87ec9d37'):
    for side in ('prefix','suffix'):
        text=(OUT/f'{name}-{side}-nonempty.stdout').read_text()
        assert text.endswith('RESULT \n')
    for bit in ('bit1','bit4'):
        assert 'RESULT -1' in (OUT/f'{name}-{bit}.stdout').read_text()
assert 'DECODE(0,0)\nDECODE(0,-1)\nDECODE(0,0)' in (OUT/'candidate-8b5bb4d5-bit0.stdout').read_text()
assert 'RESULT 0' in (OUT/'fixed-87ec9d37-bit0.stdout').read_text()
for side in ('prefix','suffix'):
    assert 'RESULT x\n' in (OUT/f'fixed-87ec9d37-{side}-empty.stdout').read_text()
print('14/14 witness and control observations verified')
