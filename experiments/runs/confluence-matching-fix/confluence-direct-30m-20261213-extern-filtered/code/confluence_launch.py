#!/usr/bin/env python3
"""Prepare and start a confluence (MFE CRC) run on termination_full.py's slots.

``prepare`` freezes a termination run's binary and spec into a new run
directory, groups the symbols whose analysis slices are byte-identical (one job
per distinct slice; see confluence_job.py) and writes the run plan.  ``start``
waits until the termination run and its solo re-runs have ended, completes
``prepare`` if it has not finished (it resumes from slices.tsv), then fixes the
deadline and becomes the termination_full.py supervisor of the run.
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
import time

from termination_monitor import atomic_write, stamp

HERE = Path(__file__).resolve().parent


def find_repo():
    for base in (HERE, Path.cwd()):
        probe = subprocess.run(['git', '-C', str(base), 'rev-parse', '--show-toplevel'],
                               capture_output=True, text=True)
        if probe.returncode == 0 and probe.stdout.strip():
            return Path(probe.stdout.strip())
    return HERE.parents[1]


# `start` runs from the run directory's own copy (<run>/code), which may live
# outside the repository tree, so resolve the repo lazily with a safe fallback.
REPO = find_repo()
CODE = ('termination_full.py', 'termination_monitor.py', 'termination_parallel_resources.py',
        'confluence_job.py', 'confluence_launch.py', 'capture_mfe.py')
MAUDE_DIR = REPO/'spectec/tools/maude'
MFE_DIR = REPO/'spectec/tools/mfe'
ENDED = ('complete', 'deadline_reached', 'interrupted')
TIMEOUT = 1800
# Direct CRC check: Full Maude load allowance (240 s) plus TIMEOUT, with margin
# for spec loading and slice emission.
DIRECT_JOB_WALL = 2400
# Base check plus at most three normalization rungs, each bounded by the CLI at
# the Full Maude load allowance (240 s) plus TIMEOUT, and spec loading on top.
NORMALIZE_JOB_WALL = 9000
JOB_WALL = DIRECT_JOB_WALL
RUN_DAYS = 7


def write_json(path, value):
    atomic_write(path, json.dumps(value, ensure_ascii=False, indent=2)+'\n')


def sha256(path):
    with open(path, 'rb') as stream:
        return hashlib.file_digest(stream, 'sha256').hexdigest()


def spec_files(source, run):
    config = json.loads((source/'config.json').read_text())
    command = next(iter(config['tools'].values()))['command']
    return [str(run/Path(p).relative_to(source)) for p in command[command.index('--all')+1:]]


def slice_digests(run, symbols, specs, cpus):
    """Digest of each symbol's emitted analysis slice, resumable through slices.tsv."""
    path = run/'slices.tsv'
    done = dict(line.split('\t')[::2] for line in path.read_text().splitlines()) if path.exists() else {}
    with path.open('a') as out:
        for symbol, size in symbols:
            if symbol in done:
                continue
            emitted = subprocess.run(['nice', '-n', '19', 'taskset', '-c', ','.join(map(str, cpus)),
                                      str(run/'bin/spectec'), 'verify', 'slice', '--symbol', symbol, *specs],
                                     stdin=subprocess.DEVNULL, capture_output=True, check=True).stdout
            done[symbol] = hashlib.sha256(emitted).hexdigest()
            out.write(f'{symbol}\t{size}\t{done[symbol]}\n')
            out.flush()
    return done


def prepare(source, run, cpus, *, normalize=False, binary=None, maude_bin=None, mfe_dir=None):
    source_config = json.loads((source/'config.json').read_text())
    sizes = dict(line.split('\t') for line in (source/'symbols.tsv').read_text().splitlines() if line)
    symbols = [(s, sizes[s]) for s in source_config['symbols']]
    if (run/'config.json').exists():
        raise ValueError('The run has already started')
    binary_source = Path(binary).resolve() if binary is not None else (source/'bin/spectec').resolve()
    run.mkdir(parents=True, exist_ok=True)
    if not (run/'bin/spectec').exists():
        (run/'bin').mkdir(parents=True, exist_ok=True)
        shutil.copy2(binary_source, run/'bin/spectec')
        (run/'bin/spectec').chmod(0o755)
    if not (run/'spec').exists():
        shutil.copytree(source/'spec', run/'spec')
    if HERE != run/'code':
        (run/'code').mkdir(exist_ok=True)
        for name in CODE:
            shutil.copy2(HERE/name, run/'code'/name)
    (run/'code/capture_mfe.py').chmod(0o755)
    specs = spec_files(source, run)
    digests = slice_digests(run, symbols, specs, cpus)
    groups = {}
    for symbol, _ in symbols:
        groups.setdefault(digests[symbol], []).append(symbol)
    groups = {members[0]: members for members in groups.values()}
    if any(len({sizes[s] for s in members}) != 1 for members in groups.values()):
        raise ValueError('Identical slices with different sizes')
    write_json(run/'groups.json', groups)
    atomic_write(run/'symbols.tsv', ''.join(f'{rep}\t{sizes[rep]}\n' for rep in groups))
    real_maude = Path(maude_bin or os.environ.get('SPECTEC_MAUDE_BIN') or (MAUDE_DIR/'maude')).resolve()
    maude_dir = real_maude.parent
    resolved_mfe = Path(mfe_dir or os.environ.get('SPECTEC_MFE_DIR') or MFE_DIR).resolve()
    job_wall = NORMALIZE_JOB_WALL if normalize else DIRECT_JOB_WALL
    environment = dict(HOME=os.environ.get('HOME', '/root'), LANG='C.UTF-8', LC_ALL='C.UTF-8', TZ='Asia/Seoul',
                       PATH='/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin',
                       TMPDIR=str(run/'tools/mfe/tmp'), PYTHONDONTWRITEBYTECODE='1',
                       SPECTEC_MAUDE_BIN=str(run/'code/capture_mfe.py'),
                       MFE_REAL_MAUDE=str(real_maude),
                       SPECTEC_MFE_DIR=str(resolved_mfe))
    (run/'tools/mfe/tmp').mkdir(parents=True, exist_ok=True)
    command = [sys.executable, '-B', str(run/'code/confluence_job.py'), '--binary', str(run/'bin/spectec'),
               '--groups', str(run/'groups.json'), '--timeout', str(TIMEOUT)]
    if normalize:
        command.append('--normalize')
    command += ['--all', *specs]
    keep = ('memory_mode', 'memory_max_bytes', 'memory_guard', 'memory_estimate', 'max_parallel',
            'monitor_cpus', 'poll_seconds', 'publish_seconds', 'slots', 'max_job_restarts', 'topology')
    plan = {k: source_config[k] for k in keep}
    retry_note = ('결론 없으면 정규화 최대 3단 재시도' if normalize
                  else '정규화 재시도 없음(직접 CRC), 원시 MFE 입출력 보존')
    plan.update(symbols=list(groups), tools=dict(mfe=dict(command=command, environment=environment)),
                tool_slots={}, timeout_seconds=TIMEOUT, job_wall_seconds=job_wall,
                queue_seed=int(dt.datetime.now().strftime('%Y%m%d')),
                status_title='P4 합류성(MFE CRC+ChC) 30분 전수 측정 (CPU 슬롯 공용 배치, 같은 슬라이스는 한 작업)',
                status_limits=f'검사당 {TIMEOUT}초(+Full Maude 적재 240초), {retry_note}; '
                              f'작업 외부 제한 {job_wall}초')
    write_json(run/'plan.json', plan)
    atomic_write(run/'README.txt', '\n'.join([
        f'P4 전체 {len(symbols)} 심볼의 MFE 합류성(CRC)·정합성(ChC), 검사당 {TIMEOUT}초.',
        f'원본 명세는 {source.name}에서, 바이너리는 {binary_source}에서 복사(SHA-256: manifest.json).',
        f'분석 슬라이스(verify slice --symbol)가 바이트 단위로 같은 심볼은 한 작업: {len(groups)}개 작업.',
        '묶음: groups.json(대표 → 구성원), 슬라이스 해시: slices.tsv. CLI가 구성원을 =대표 복사 행으로 확인.',
        '종료성 측정과 같은 6개 CPU 슬롯·메모리 감시(code/termination_full.py), 상한 없음.',
        ('결론 없는 검사(MAYBE/TIMEOUT/ERROR)는 CLI가 정규화 사다리로 재시도; 정규화 YES만 승격.'
         if normalize else '정규화 재시도 없이(직접 CRC) 원 슬라이스 직접 판정만 기록.'),
        'MFE 원시 입출력은 capture_mfe.py 래퍼가 attempt-*/proofs/<pid>/ 아래에 보존.',
        f'작업 외부 제한 {job_wall}초 초과는 HARNESS_TIMEOUT. RESOURCE_LIMIT는 도구 판정이 아님.',
        '진행: STATUS.txt / progress.json / results.tsv. 원본: tools/mfe/jobs/<index>/attempt-*/confluence.tsv.',
        '중단: 루트에 stop.request 생성.'])+'\n')
    inputs =[run/'bin/spectec', *sorted(p for p in (run/'spec').rglob('*') if p.is_file()),
              *(run/'code'/name for name in CODE), run/'groups.json', run/'symbols.tsv',
              *sorted(p for p in maude_dir.iterdir() if p.is_file()),
              *sorted(p for p in (resolved_mfe/'src').rglob('*') if p.is_file())]
    head = subprocess.run(['git', '-C', str(REPO), 'rev-parse', 'HEAD'], capture_output=True, text=True).stdout.strip()
    write_json(run/'manifest.json', dict(
        created_at=stamp(), source_run=str(source), binary_source=str(binary_source),
        source_git_commit=json.loads((source/'manifest.json').read_text()).get('git_commit'), git_commit=head,
        files=[dict(path=str(p), sha256=sha256(p), bytes=p.stat().st_size) for p in inputs]))
    return groups


def alive(pattern):
    return bool(subprocess.run(['pgrep', '-f', pattern], capture_output=True, text=True).stdout.strip())


def start(run, source, cpus, *, normalize=False, binary=None, maude_bin=None, mfe_dir=None, run_days=RUN_DAYS):
    """Wait for the termination run and its solo re-runs, finish preparing, then
    supervise this run: nothing of it runs while those are measuring."""
    run.mkdir(parents=True, exist_ok=True)
    source_config = json.loads((source/'config.json').read_text())
    os.sched_setaffinity(0, source_config['monitor_cpus'])
    give_up = source_config['deadline_epoch'] + 2*86400
    while True:
        if (run/'stop.request').exists():
            atomic_write(run/'STATUS.txt', f'상태: stopped\n갱신: {stamp()}\nstop.request로 대기 중단\n')
            return 1
        progress = json.loads((source/'progress.json').read_text())
        sweep_running = alive(f'{source}/code/termination_full.py')
        solo_running = alive(f'{source}/solo-nattpp-maybe/solo.py')
        if progress['state'] in ENDED and not sweep_running and not solo_running:
            break
        if time.time() > give_up:
            atomic_write(run/'STATUS.txt', f'상태: gave_up\n갱신: {stamp()}\n종료성 측정이 마감+2일까지 끝나지 않음\n')
            return 1
        atomic_write(run/'STATUS.txt', '\n'.join([
            'P4 합류성(MFE) 측정 — 시작 대기', f'갱신: {stamp()}', '상태: waiting',
            f"종료성 sweep: {progress['state']} ({progress['completed']}/{progress['total']}), "
            f"프로세스 {'실행 중' if sweep_running else '없음'}",
            f"nattpp 단독 재실행: {'실행/대기 중' if solo_running else '없음'}",
            '둘 다 끝나면 슬라이스 묶음 계산(slices.tsv)을 마저 하고, 마감을 시작+7일로 정해 측정을 시작한다.'])+'\n')
        time.sleep(60)
    if not (run/'plan.json').exists():
        atomic_write(run/'STATUS.txt', f'P4 합류성(MFE) 측정 — 준비\n갱신: {stamp()}\n상태: preparing\n'
                                       '슬라이스 묶음 계산 중(slices.tsv)\n')
        prepare(source, run, cpus, normalize=normalize, binary=binary, maude_bin=maude_bin, mfe_dir=mfe_dir)
    now = time.time()
    config = json.loads((run/'plan.json').read_text())
    config.update(started_at=stamp(), deadline_epoch=float(int(now + run_days*86400)))
    write_json(run/'config.json', config)
    kst = dt.timezone(dt.timedelta(hours=9))
    supervisor = [sys.executable, '-B', str(run/'code/termination_full.py'), str(run)]
    write_json(run/'launch.json', dict(pid=os.getpid(), started_at=config['started_at'],
                                       deadline_at=dt.datetime.fromtimestamp(config['deadline_epoch'], kst).isoformat(),
                                       command=supervisor))
    with (run/'README.txt').open('a') as readme:
        readme.write(f"\n[{config['started_at']}] 종료성 측정과 nattpp 단독 재실행 종료 확인 후 자동 시작. "
                     f"마감 {dt.datetime.fromtimestamp(config['deadline_epoch'], kst).isoformat()}.\n")
    os.execv(sys.executable, supervisor)


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('action', choices=('prepare', 'start'))
    parser.add_argument('run', type=Path)
    parser.add_argument('--source', type=Path, required=True, help='termination run directory')
    parser.add_argument('--cpus', default='30,31', help='CPUs for slice emission during prepare')
    parser.add_argument('--normalize', action='store_true',
                        help='retry inconclusive slices through the CRC normalization ladder '
                             '(default: one direct CRC check per slice)')
    parser.add_argument('--binary', type=Path,
                        help='spectec binary to freeze instead of <source>/bin/spectec')
    parser.add_argument('--maude-bin', type=Path, help='real Maude binary wrapped by capture_mfe.py')
    parser.add_argument('--mfe-dir', type=Path, help='MFE directory containing src/mfe.maude')
    parser.add_argument('--run-days', type=int, default=RUN_DAYS,
                        help=f'deadline duration in days from start (default {RUN_DAYS})')
    args = parser.parse_args()
    run, source = args.run.resolve(), args.source.resolve()
    cpus = [int(c) for c in args.cpus.split(',')]
    if args.action == 'prepare':
        groups = prepare(source, run, cpus, normalize=args.normalize, binary=args.binary,
                         maude_bin=args.maude_bin, mfe_dir=args.mfe_dir)
        print(f'{len(groups)} jobs for {sum(map(len, groups.values()))} symbols')
    else:
        sys.exit(start(run, source, cpus, normalize=args.normalize, binary=args.binary,
                       maude_bin=args.maude_bin, mfe_dir=args.mfe_dir, run_days=args.run_days))
