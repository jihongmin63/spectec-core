#!/usr/bin/env python3
"""Prepare a termination_full.py run directory for the 69145b19 remeasure.

The run reuses the paper run's configuration (paper/data/2026-12-06-134552/
config.json) and changes only what this server or the changed-symbol scope
requires: the symbol list, paths (binary, spec copy, tools, TMPDIR), the
deadline, and the CPU topology snapshot (checked equal to the paper's).
The CLI form is the current `verify termination`.
"""
import argparse
import datetime as dt
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys

KST = dt.timezone(dt.timedelta(hours=9))
CODE = ('termination_full.py', 'termination_monitor.py', 'termination_parallel_resources.py')
TOOL_BINS = dict(
    SPECTEC_APROVE_BIN='aprove/runme', SPECTEC_NATT_BIN='natt/bin/NaTT.exe',
    SPECTEC_MUTERM_BIN='muterm/bin/muterm', SPECTEC_NTI_BIN='nti/runme',
    SPECTEC_MINT_BIN='mint/bin/mint', SPECTEC_NATTPP_BIN='nattpp/bin/natt++')


def sha256(path):
    with open(path, 'rb') as stream:
        return hashlib.file_digest(stream, 'sha256').hexdigest()


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('run', type=Path)
    p.add_argument('--base-config', type=Path, required=True)
    p.add_argument('--binary', type=Path, required=True)
    p.add_argument('--spec-root', type=Path, required=True)
    p.add_argument('--symbols', type=Path, required=True, help='target symbols, one per line')
    p.add_argument('--sizes', type=Path, required=True, help='verify slice --list-symbols output of --binary')
    p.add_argument('--harness', type=Path, required=True, help='eval/sweeps of the harness worktree')
    p.add_argument('--tools-root', type=Path, required=True)
    p.add_argument('--cwd', type=Path, required=True)
    p.add_argument('--java-home', type=Path, required=True)
    p.add_argument('--git-commit', required=True)
    p.add_argument('--harness-commit', required=True)
    p.add_argument('--days', type=int, default=7)
    a = p.parse_args()

    run = a.run.resolve()
    if run.exists():
        raise SystemExit(f'{run} exists; use a new run directory')
    base = json.loads(a.base_config.read_text())
    targets = set(a.symbols.read_text().split())
    symbols = [s for s in base['symbols'] if s in targets]
    if set(symbols) != targets:
        raise SystemExit('target symbols outside the paper symbol list')
    sizes = dict(line.split('\t') for line in a.sizes.read_text().splitlines() if line)

    sys.path.insert(0, str(a.harness))
    from termination_parallel_resources import topology_snapshot  # noqa: E402
    topology = topology_snapshot()
    if topology != base['topology']:
        raise SystemExit('CPU topology differs from the paper run; slots must be redrawn')

    (run/'bin').mkdir(parents=True)
    shutil.copy2(a.binary, run/'bin/spectec')
    (run/'bin/spectec').chmod(0o755)
    shutil.copytree(a.spec_root, run/'spec')
    (run/'code').mkdir()
    for name in CODE:
        shutil.copy2(a.harness/name, run/'code'/name)

    base_command = next(iter(base['tools'].values()))['command']
    base_root = Path(base_command[0]).parents[1]
    rel_specs = [Path(x).relative_to(base_root/'spec') for x in base_command[base_command.index('--all')+1:]]
    present = sorted(p.relative_to(run/'spec') for p in (run/'spec').rglob('*.spectec'))
    if sorted(rel_specs) != present:
        raise SystemExit('spec file set differs from the paper run command')
    specs = [str(run/'spec'/r) for r in rel_specs]

    tools = {}
    for name, spec in base['tools'].items():
        env = dict(spec['environment'])
        env.update(HOME=os.environ.get('HOME', '/root'),
                   PATH=f"{a.tools_root/'z3'}:/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin",
                   JAVA_HOME=str(a.java_home), TMPDIR=str(run/'tools'/name/'tmp'))
        for var, rel in TOOL_BINS.items():
            env[var] = str(a.tools_root/rel)
        (run/'tools'/name/'tmp').mkdir(parents=True)
        command = [str(run/'bin/spectec'), 'verify', 'termination', '--tool', name,
                   '--timeout', str(base['timeout_seconds']),
                   '--out', str(run/'tools'/name/'results.tsv'),
                   '--proof-dir', str(run/'tools'/name/'proofs'), '--all', *specs]
        tools[name] = dict(command=command, cwd=str(a.cwd), environment=env)

    now = dt.datetime.now(KST)
    keep = ('timeout_seconds', 'memory_mode', 'memory_max_bytes', 'memory_guard', 'max_parallel',
            'monitor_cpus', 'poll_seconds', 'publish_seconds', 'job_wall_seconds', 'slots',
            'memory_estimate', 'queue_seed', 'max_job_restarts', 'tool_slots')
    config = dict(symbols=symbols, timeout_seconds=base['timeout_seconds'],
                  deadline_epoch=float(int(now.timestamp() + a.days*86400)), topology=topology)
    config.update({k: base[k] for k in keep})
    config.update(tools=tools, started_at=now.isoformat(timespec='seconds'),
                  status_title=f'P4 종료성 30분 재측정 ({a.git_commit[:8]} 분석 입력 변경 {len(symbols)}심볼 × 6도구, CPU 슬롯 공용 배치)')
    (run/'config.json').write_text(json.dumps(config, ensure_ascii=False, indent=2)+'\n')
    (run/'symbols.tsv').write_text(''.join(f'{s}\t{sizes[s]}\n' for s in symbols))

    artifacts = [a.tools_root/'aprove/aprove.jar', a.tools_root/'aprove/runme',
                 a.tools_root/'natt/bin/NaTT.exe', a.tools_root/'nattpp/bin/natt++',
                 a.tools_root/'mint/bin/mint', a.tools_root/'nti/bin/nti.jar', a.tools_root/'nti/runme',
                 a.tools_root/'z3/z3', a.java_home/'bin/java',
                 *sorted(p for p in (a.tools_root/'muterm/bin').iterdir() if p.is_file())]
    inputs = [run/'bin/spectec', *sorted((run/'spec').rglob('*.spectec')),
              *(run/'code'/n for n in CODE), run/'symbols.tsv', *artifacts]
    manifest = dict(created_at=now.isoformat(timespec='seconds'), git_commit=a.git_commit,
                    harness_commit=a.harness_commit, binary_source=str(a.binary.resolve()),
                    base_config=str(a.base_config.resolve()),
                    files=[dict(path=str(p.resolve() if p.is_symlink() else p), sha256=sha256(p),
                                bytes=p.stat().st_size) for p in inputs])
    (run/'manifest.json').write_text(json.dumps(manifest, ensure_ascii=False, indent=2)+'\n')
    print(f'{run}: {len(symbols)} symbols x {len(tools)} tools = {len(symbols)*len(tools)} jobs')


if __name__ == '__main__':
    main()
