#!/usr/bin/env python3
"""Fresh, serial interpreter-guided experiments. Never resumes or edits old rows."""
import argparse
import csv
import datetime as dt
import hashlib
import json
import os
from pathlib import Path
import signal
import subprocess
import time

os.environ['TZ'] = 'Asia/Seoul'
time.tzset()
ROOT = Path(__file__).resolve().parents[3]
EXE = ROOT / '_build/default/spectec/test/rewrite/interp_guided_experiment.exe'
KST = dt.timezone(dt.timedelta(hours=9))


def now():
    return dt.datetime.now(KST).isoformat()


def save(path, value):
    with path.open('x') as stream:
        json.dump(value, stream, indent=2, ensure_ascii=False)
        stream.write('\n')


def memory():
    base = Path('/sys/fs/cgroup')
    stat = dict(line.split() for line in (base / 'memory.stat').read_text().splitlines())
    current = int((base / 'memory.current').read_text())
    limit = int((base / 'memory.max').read_text())
    working = current - int(stat['inactive_file']) - int(stat['slab_reclaimable'])
    return dict(current=current, limit=limit, working=working, headroom=limit-working)


def run(directory, args, wall_limit=300, rss_limit=4 * 2**30):
    directory.mkdir()
    before = memory()
    waiting = time.monotonic()
    waits = []
    while before['headroom'] < rss_limit + 2 * 2**30:
        waits.append(dict(time_kst=now(), memory=before))
        (directory / 'resource-wait.json').write_text(json.dumps(waits, indent=2) + '\n')
        print(json.dumps(dict(waiting_for_memory=str(directory), time_kst=now(), memory=before)), flush=True)
        if time.monotonic() - waiting >= 1800:
            raise RuntimeError('working-memory headroom unavailable for 30 minutes; existing jobs untouched')
        time.sleep(15)
        before = memory()
    command = [str(EXE), *map(str, args)]
    save(directory / 'command.json', dict(argv=command, cwd=str(ROOT), started_kst=now(), memory=before,
                                         rss_limit_bytes=rss_limit, wall_limit_s=wall_limit))
    started = time.monotonic()
    rss = 0
    status = 'COMPLETED'
    with (directory / 'stdout.log').open('x') as stdout, (directory / 'stderr.log').open('x') as stderr:
        child = subprocess.Popen(command, cwd=ROOT, stdout=stdout, stderr=stderr, start_new_session=True)
        usage = None
        while child.returncode is None:
            pid, exit_status, child_usage = os.wait4(child.pid, os.WNOHANG)
            if pid:
                child.returncode = os.waitstatus_to_exitcode(exit_status)
                usage = child_usage
                break
            try:
                fields = dict(line.split(':', 1) for line in Path(f'/proc/{child.pid}/status').read_text().splitlines() if ':' in line)
                rss = max(rss, int(fields.get('VmHWM', '0 kB').split()[0]) * 1024)
            except (FileNotFoundError, ProcessLookupError):
                pass
            if rss > rss_limit:
                status = 'RSS_LIMIT'
            elif time.monotonic() - started > wall_limit:
                status = 'PROCESS_TIME_LIMIT'
            if status != 'COMPLETED':
                os.killpg(child.pid, signal.SIGKILL)
                _, exit_status, usage = os.wait4(child.pid, 0)
                child.returncode = os.waitstatus_to_exitcode(exit_status)
                break
            time.sleep(.02)
        returncode = child.returncode
        rss = max(rss, int(usage.ru_maxrss)*1024)
    if status == 'COMPLETED' and returncode:
        status = 'ERROR'
    report = dict(status=status, returncode=returncode, wall_s=time.monotonic()-started,
                  max_rss_bytes=rss, ended_kst=now())
    save(directory / 'process.json', report)
    return report


def load(path):
    return json.loads(path.read_text()) if path.exists() else {}


def run_case(out, name, export_args, budgets, *, local=False, rss_limit=4 * 2**30):
    def execute(directory, args, wall_limit=300):
        return run(directory, args, wall_limit=wall_limit, rss_limit=rss_limit)

    case = out / name
    case.mkdir()
    export_dir = case / 'export'
    collected = execute(case / 'collect', [*export_args[:1], export_dir, *export_args[1:]], wall_limit=900)
    if collected['status'] != 'COMPLETED':
        return [dict(case=name, budget_s='', collect_status=collected['status'],
                     max_rss_bytes=collected['max_rss_bytes'])]
    collection = load(export_dir / 'export.json')
    if local:
        old = ROOT / '_test/trs-guided-20261203-1203/final-v1/routing/budget-30/obligations.json'
        for guided in ['candidates', 'on']:
            execute(case / ('local-process-' + guided), ['local', export_dir, case / ('local-' + guided),
                10, guided, old], wall_limit=180)
    rows = []
    for budget in budgets:
        result = case / f'budget-{budget:g}'
        build = execute(case / f'construct-{budget:g}', ['construct', export_dir, result, budget, 'on'],
                    wall_limit=300+2*budget)
        construction = load(result / 'construction.json')
        replays = {}
        for target, filename in [('sorted', 'sorted.cert'), ('raw', 'raw.trace')]:
            if (result / filename).exists():
                replays[target] = execute(case / f'replay-{target}-{budget:g}',
                    [f'replay-{target}', export_dir, result])
        compared = None
        if replays and all(r['status'] == 'COMPLETED' for r in replays.values()):
            compared = execute(case / f'compare-{budget:g}', ['compare', export_dir, result])
        reports = [collected, build, *replays.values(), *([compared] if compared else [])]
        comparison = load(result / 'comparison.json')
        row = dict(case=name, budget_s=budget, collect_status=collected['status'],
                   collect_s=collection.get('collect_s'), serialize_guide_s=collection.get('serialize_guide_s'),
                   export_wall_s=collected['wall_s'], construct_process_status=build['status'],
                   sorted_status=construction.get('sorted_status', build['status']),
                   raw_status=construction.get('raw_status', build['status']),
                   sorted_build_s=construction.get('sorted_build_s'), raw_build_s=construction.get('raw_build_s'),
                   sorted_first_witness_s=construction.get('sorted_first_witness_s'),
                   raw_first_witness_s=construction.get('raw_first_witness_s'),
                   raw_steps=construction.get('raw_steps'), sorted_steps=construction.get('sorted_steps'),
                   raw_visited=construction.get('raw_visited'), raw_attempts=construction.get('raw_attempts'),
                   raw_transitions=construction.get('raw_transitions'), raw_cache_hits=construction.get('raw_cache_hits'),
                   raw_hints_used=construction.get('raw_hints_used'), sorted_states=construction.get('sorted_states'),
                   total_wall_s=sum(r['wall_s'] for r in reports),
                   max_rss_bytes=max(r['max_rss_bytes'] for r in reports),
                   interpreter_raw=comparison.get('interpreter_raw'),
                   interpreter_sorted=comparison.get('interpreter_sorted'), sorted_raw=comparison.get('sorted_raw'))
        row.update(collection.get('phase_seconds', {}))
        row['guide_write_s'] = collection.get('guide_write_s')
        for field in ['raw_subtrace_hits', 'raw_premise_scopes', 'raw_position_hints']:
            row[field] = construction.get(field)
        for field in ['load_s', 'compile_s', 'prepare_s', 'provenance_s', 'nodes', 'discarded_nodes']:
            row[field] = collection.get(field)
        for field in ['setup_s', 'signature_s', 'raw_setup_s', 'raw_backtracks', 'sorted_top_steps']:
            row[field] = construction.get(field)
        for field in ['entries', 'unmapped_calls']:
            row['guide_'+field] = collection.get('guide', {}).get(field)
        for field in ['exact_hits', 'fallback_hits', 'scoped_hits', 'iteration_hits', 'cache_origins']:
            row['guide_'+field] = construction.get('guide', {}).get(field)
        elapsed = collected['wall_s'] + build['wall_s']
        verified_times = {}
        for target, process in replays.items():
            elapsed += process['wall_s']
            if process['status'] == 'COMPLETED':
                verified_times[target] = elapsed
        for target in ['raw', 'sorted']:
            replay = load(result / f'{target}-replay.json')
            row[target+'_candidate_status'] = row[target+'_status']
            row[target+'_replay_status'] = replays.get(target, {}).get('status', 'NO_WITNESS')
            if target in replays:
                row[target+'_status'] = replay.get('status', replays[target]['status'])
            row[target+'_replay_setup_s'] = replay.get('setup_s')
            row[target+'_replay_wall_s'] = replays.get(target, {}).get('wall_s')
            row[target+'_first_verified_s'] = verified_times.get(target)
            row[target+'_replay_s'] = replay.get('replay_s')
            row[target+'_decode_s'] = replay.get('decode_s')
            row[target+'_compare_s'] = replay.get('compare_s')
            obligations = load(result / f'{target}-obligations.json')
            row[target+'_first_obligation'] = str(result / f'{target}-obligations.json') if obligations else ''
        row['value_comparison_s'] = comparison.get('comparison_s')
        row['comparison_recheck_s'] = comparison.get('recheck_s')
        row['comparison_process_status'] = compared['status'] if compared else 'NO_COMPARISON'
        rows.append(row)
        print(json.dumps(row, ensure_ascii=False), flush=True)
    return rows


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('--out', type=Path, required=True)
    parser.add_argument('--budgets', nargs='+', type=float, default=[2, 10, 30])
    parser.add_argument('--cases', nargs='+', default=['toy', 'empty', 'typedef', 'action', 'routing', 'parser', 'entries'])
    parser.add_argument('--rss-limit-gib', type=float, default=4)
    args = parser.parse_args()
    if args.rss_limit_gib <= 0:
        parser.error('--rss-limit-gib must be positive')
    out = args.out.resolve()
    out.mkdir(parents=True, exist_ok=False)
    save(out / 'run.json', dict(started_kst=now(), budgets=args.budgets, cases=args.cases,
                              rss_limit_gib=args.rss_limit_gib,
                              executable=str(EXE), executable_digest=hashlib.sha256(EXE.read_bytes()).hexdigest(),
                              git_head=subprocess.check_output(['git', 'rev-parse', 'HEAD'], cwd=ROOT, text=True).strip(),
                              memory=memory()))
    main_root = Path('/root/spectec-core')
    corpus = main_root / 'spectec/testdata/interp/p4/p4c/p4_16_samples'
    include = main_root / 'spectec/testdata/interp/p4/p4c/includes'
    specs = sorted((ROOT / 'spectec/specs/p4').rglob('*.spectec'))
    paths = dict(empty=ROOT/'_test/trs-run/empty.p4', typedef=ROOT/'_test/trs-run/typedef.p4',
                 action=ROOT/'_test/trs-run/action.p4', routing=corpus/'basic_routing-bmv2.p4',
                 parser=corpus/'parser-unroll-test3.p4', entries=corpus/'init-entries-bmv2.p4')
    rows = []
    for name in args.cases:
        (out / 'progress.json').write_text(json.dumps(dict(case=name, time_kst=now(), completed_rows=len(rows))))
        export_args = ['toy'] if name == 'toy' else ['export', paths[name], include, *specs]
        rows += run_case(out, name, export_args, [2] if name == 'toy' else args.budgets, local=name=='routing',
                         rss_limit=int(args.rss_limit_gib * 2**30))
        # One new table belongs to this run; only append measurements from this run.
        columns = sorted({key for row in rows for key in row})
        with (out / 'results.tsv').open('w', newline='') as stream:
            writer = csv.DictWriter(stream, columns, delimiter='\t')
            writer.writeheader()
            writer.writerows(rows)
    save(out / 'finished.json', dict(finished_kst=now(), rows=len(rows)))


if __name__ == '__main__':
    main()
