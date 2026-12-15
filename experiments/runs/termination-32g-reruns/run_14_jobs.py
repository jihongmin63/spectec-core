#!/usr/bin/env python3
"""Run the 14 unchanged-symbol termination jobs solo under a 32 GiB per-job RSS limit.

10 early-RL (<32 GiB) jobs + 4 NaTT ERROR (<=32 GiB) jobs from the 11/25 sweep.
Reuses the exact frozen 11/25 spec/binaries/commands (read-only) and writes all
outputs and tmp files under <run_dir>.
"""
import argparse
import copy
import datetime as dt
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import time

GIB = 2**30
LIMIT_BYTES = 32 * GIB
KST = dt.timezone(dt.timedelta(hours=9))
SOURCE_1125 = Path('/root/spectec-core/sweeps/termination-full-30m-20261125-153402')
HARNESS = Path('/root/spectec-core/sweeps/remeasure-69145b19/harness-d0171415')

JOBS = [
    # 10 early-RL (< 32 GiB) in unchanged 908 symbols
    ('aprove', '$cast_tuple'),
    ('aprove', '$bin_shr'),
    ('natt', '$bin_satplus'),
    ('natt', '$specialize_typeDefIR'),
    ('muterm', '$lift_controlBodyIR'),
    ('muterm', '$lift_statementIR'),
    ('muterm', '$repeat__strict'),
    ('mint', '$cast_to_enum_prime'),
    ('mint', '$lift_tableActionListIR'),
    ('mint', '$find_overloaded_parameterListIR_of_parserApplyMethodTypeIR_parserApplyMethodTypeIR'),
    # 4 NaTT ERROR (signal -8, <= 32 GiB) in unchanged 908 symbols
    ('natt', '$capture_avoiding'),
    ('natt', '$chain_casts_sequenceTypeIR'),
    ('natt', '$cast_op'),
    ('natt', '$specialize_callableTypeDefIR'),
]


def stamp():
    return dt.datetime.now(KST).isoformat(timespec='seconds')


def prepare(run_dir: Path):
    src_cfg = json.loads((SOURCE_1125 / 'config.json').read_text())
    symbols = list(dict.fromkeys(sym for _, sym in JOBS))
    tools_needed = sorted({t for t, _ in JOBS})
    for _, sym in JOBS:
        assert sym in src_cfg['symbols'], f'Missing symbol in 11/25 config: {sym}'
    (run_dir / 'code').mkdir(parents=True, exist_ok=True)
    for fn in ('termination_full.py', 'termination_monitor.py', 'termination_parallel_resources.py'):
        shutil.copy2(HARNESS / fn, run_dir / 'code' / fn)
    tools = {}
    for t in tools_needed:
        spec = copy.deepcopy(src_cfg['tools'][t])
        tmp_dir = run_dir / 'tmp' / t
        tmp_dir.mkdir(parents=True, exist_ok=True)
        spec['environment']['TMPDIR'] = str(tmp_dir)
        tools[t] = spec
    cfg = copy.deepcopy(src_cfg)
    cfg.update(
        symbols=symbols,
        tools=tools,
        slots=[[0, 1, 16, 17]],
        max_parallel=1,
        started_at=stamp(),
        deadline_epoch=float(int(time.time() + 7 * 86400)),
        job_rss_limit_bytes=LIMIT_BYTES,
        status_title='P4 종료성 32GiB 단독 재측정 (11/25 미변경 조기 RL 10건 + NaTT ERROR 4건)',
        status_limits='solver 제한: 1800초; 외부 제한: 2400초; 작업당 RSS 상한: 32GiB',
    )
    (run_dir / 'config.json').write_text(json.dumps(cfg, ensure_ascii=False, indent=2) + '\n')
    return cfg, {s: i for i, s in enumerate(symbols)}


def publish(run_dir: Path, sym_idx: dict, state: str, current=None):
    rows = []
    for tool, sym in JOBS:
        res_p = run_dir / 'tools' / tool / 'jobs' / f'{sym_idx[sym]:04d}' / 'result.json'
        if res_p.exists():
            rows.append(json.loads(res_p.read_text()))
    cols = ['symbol', 'tool', 'verdict', 'seconds', 'wall_seconds', 'peak_rss_bytes', 'finished_at', 'slot']
    tsv = ['\t'.join(cols)] + ['\t'.join(str(r.get(k, '')) for k in cols) for r in rows]
    (run_dir / 'results.tsv').write_text('\n'.join(tsv) + '\n')
    lines = [
        'P4 종료성 32GiB 단독 재측정 (조기 RL 10건 + NaTT ERROR 4건)',
        f'갱신: {stamp()}',
        f'상태: {state}',
        f'완료: {len(rows)} / {len(JOBS)}',
    ]
    if current:
        lines.append(f'실행 중: {current[0]} {current[1]}')
    (run_dir / 'STATUS.txt').write_text('\n'.join(lines) + '\n')
    return len(rows)


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('run_dir', type=Path)
    p.add_argument('--dry-run', action='store_true')
    args = p.parse_args()
    run_dir = args.run_dir.resolve()
    cfg, sym_idx = prepare(run_dir)
    if args.dry_run:
        print(f'DRY-RUN OK: {len(JOBS)} jobs, {len(cfg["symbols"])} unique symbols, '
              f'limit={cfg["job_rss_limit_bytes"] // GIB} GiB, slot={cfg["slots"][0]}')
        return 0
    stop_file = run_dir.parent / 'stop.request'
    for tool, sym in JOBS:
        if stop_file.exists():
            publish(run_dir, sym_idx, 'stopped')
            return 1
        idx = sym_idx[sym]
        job_dir = run_dir / 'tools' / tool / 'jobs' / f'{idx:04d}'
        if (job_dir / 'result.json').exists():
            continue
        publish(run_dir, sym_idx, 'running', (tool, sym))
        cmd = [sys.executable, '-B', str(run_dir / 'code' / 'termination_full.py'),
               str(run_dir), '--job', tool, str(idx), '--slot', '0']
        rc = subprocess.call(cmd, stdin=subprocess.DEVNULL)
        if rc == 3:
            attempts = sorted(job_dir.glob('attempt-*/resource-limit.json'))
            if attempts and not (job_dir / 'result.json').exists():
                (job_dir / 'result.json').write_text(attempts[-1].read_text())
        publish(run_dir, sym_idx, 'running')
    done = publish(run_dir, sym_idx, 'complete')
    print(f'Completed {done}/{len(JOBS)} jobs at {stamp()}')
    return 0


if __name__ == '__main__':
    raise SystemExit(main())
