#!/usr/bin/env python3
"""Serial, bounded proof-TRS/IL oracle. Always writes a NEW run directory.

Uses run --trs --check-p4, independently of native/structural Maude TSVs.
No implicit resume: changing code, spec, limits or corpus requires a new run.
"""
import argparse
import collections
import csv
import datetime
import hashlib
import json
import os
from pathlib import Path
import re
import signal
import subprocess
import time
from zoneinfo import ZoneInfo

SUMMARY = ['completion', 'match_found', 'different_found', 'value_forms',
           'stuck_forms', 'decode_errors', 'interpreter', 'visited', 'expanded',
           'transitions', 'search_seconds']
FIELDS = ['path', 'status'] + SUMMARY + ['batch', 'batch_exit', 'batch_wall_seconds', 'log']


def make_output(path):
    path.mkdir(parents=True, exist_ok=False)
    (path / 'logs').mkdir()


def blocks(text, paths):
    if len(paths) == 1:
        return {paths[0]: text}
    result = {}
    label = None
    for line in text.splitlines(keepends=True):
        if line.startswith('=== ') and line.rstrip().endswith(' ==='):
            label = line.rstrip()[4:-4]
            if label not in paths or label in result:
                raise ValueError('unexpected or duplicate batch label: ' + label)
            result[label] = ''
        elif label is not None:
            result[label] += line
    if set(result) != set(paths):
        raise ValueError('missing batch output')
    return result


def classify(text, code):
    rows = [line.split('\t')[1:] for line in text.splitlines()
            if line.startswith('trs-summary\t')]
    if len(rows) == 1 and len(rows[0]) == len(SUMMARY):
        row = dict(zip(SUMMARY, rows[0]))
        if row['different_found'] == 'true':
            status = 'DIFFERENT'
        elif row['interpreter'] == 'ERROR':
            status = 'INTERPRETER_ERROR'
        elif row['decode_errors'] != '0':
            status = 'DECODE_ERROR'
        elif row['completion'] != 'COMPLETE':
            status = 'INCOMPLETE'
        elif row['match_found'] == 'true':
            status = 'MATCH_COMPLETE'
        else:
            status = 'NO_RESULT'
        return dict(row, status=status)
    if code == 124:
        status = 'PROCESS_TIMEOUT'
    elif 'ERROR: input:' in text:
        status = 'INPUT_ERROR'
    else:
        status = 'PROCESS_ERROR'
    return dict.fromkeys(SUMMARY, '-') | {'status': status}


def sha(path):
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()


def execute(command, timeout, stdout, stderr):
    start = time.monotonic()
    with stdout.open('w') as out, stderr.open('w') as err:
        process = subprocess.Popen(command, stdout=out, stderr=err,
                                   env=dict(os.environ, TZ='Asia/Seoul'),
                                   start_new_session=True)
        try:
            code = process.wait(timeout=timeout)
        except subprocess.TimeoutExpired:
            os.killpg(process.pid, signal.SIGKILL)
            process.wait()
            code = 124
        except BaseException:
            if process.poll() is None:
                os.killpg(process.pid, signal.SIGKILL)
                process.wait()
            raise
    return code, time.monotonic() - start


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('files', nargs='*', help='P4 files, in execution order')
    parser.add_argument('--corpus-list', type=Path, help='one P4 filename per line')
    parser.add_argument('--exe', type=Path, default=Path('./spectecx'), help='built launcher with P4 plugin')
    parser.add_argument('--spec-dir', type=Path, default=Path('spectec/specs/p4'))
    parser.add_argument('-i', '--include', action='append', default=[])
    parser.add_argument('--out', type=Path, required=True, help='NEW directory, never an existing native/structural TSV')
    parser.add_argument('--max-states', type=int, default=10000)
    parser.add_argument('--timeout', type=int, default=5, help='seconds of TRS search per input')
    parser.add_argument('--batch-timeout', type=int, default=300, help='whole process seconds, including compilation and interpreter')
    parser.add_argument('--chunk', type=int, default=4, help='inputs per process; processes run serially')
    parser.add_argument('--traces', action='store_true')
    args = parser.parse_args()
    if min(args.max_states, args.chunk, args.batch_timeout) < 1 or args.timeout < 0:
        parser.error('limits/chunk must be positive; search timeout may be zero')
    files = args.files + (args.corpus_list.read_text().splitlines() if args.corpus_list else [])
    files = list(dict.fromkeys(str(Path(p).resolve()) for p in files if p.strip()))
    if not files or any(not Path(p).is_file() or '\n' in p or '\t' in p for p in files):
        parser.error('provide existing P4 inputs without tabs or newlines')
    exe = args.exe.resolve()
    if not exe.is_file() or not os.access(exe, os.X_OK):
        parser.error('build a launcher first, then pass --exe')
    # Same natural numeric section ordering used by Spectec.collect_spec_files.
    def natural(path):
        return [int(s) if s.isdigit() else s for s in re.split(r'(\d+)', str(path))]
    specs = sorted(args.spec_dir.resolve().rglob('*.spectec'), key=natural)
    if not specs:
        parser.error('no .spectec files under --spec-dir')
    try:
        make_output(args.out)
    except FileExistsError:
        parser.error('--out already exists; use a fresh directory for a full measurement')
    manifest = {
        'created_kst': datetime.datetime.now(ZoneInfo('Asia/Seoul')).isoformat(),
        'surface': 'termination-proof-trs', 'exe': str(exe), 'exe_sha256': sha(exe),
        'max_states': args.max_states, 'timeout': args.timeout, 'batch_timeout': args.batch_timeout,
        'chunk': args.chunk, 'includes': args.include,
        'spec_sha256': {str(p): sha(p) for p in specs},
        'input_sha256': {p: sha(p) for p in files}, 'batches': [],
    }
    manifest_path = args.out / 'manifest.json'
    rows = []
    with (args.out / 'results.tsv').open('w', newline='') as stream:
        writer = csv.DictWriter(stream, fieldnames=FIELDS, delimiter='\t')
        writer.writeheader()
        for batch, offset in enumerate(range(0, len(files), args.chunk)):
            paths = files[offset:offset + args.chunk]
            log = args.out / 'logs' / f'{batch:04d}'
            command = [str(exe), 'run', '--trs', '--check-p4', '--max-states', str(args.max_states), '--timeout', str(args.timeout)]
            for inc in args.include:
                command += ['-i', inc]
            for path in paths:
                command += ['--p4', path]
            if args.traces:
                command += ['--trace-dir', str(args.out / f'traces-{batch:04d}')]
            command += list(map(str, specs))
            record = {'command': command, 'inputs': paths, 'status': 'RUNNING'}
            manifest['batches'].append(record)
            manifest_path.write_text(json.dumps(manifest, indent=2) + '\n')
            code, wall = execute(command, args.batch_timeout, log.with_suffix('.stdout'), log.with_suffix('.stderr'))
            text = log.with_suffix('.stdout').read_text()
            try:
                output = blocks(text, paths)
            except ValueError as error:
                record['attribution_error'] = str(error)
                output = dict.fromkeys(paths, '')
            for path in paths:
                row = classify(output[path], code) | {
                    'path': path, 'batch': batch, 'batch_exit': code,
                    'batch_wall_seconds': f'{wall:.6f}', 'log': str(log),
                }
                writer.writerow(row)
                rows.append(row)
            stream.flush()
            record.update(status='DONE', exit=code, wall_seconds=wall)
            manifest_path.write_text(json.dumps(manifest, indent=2) + '\n')
            print(f"{datetime.datetime.now(ZoneInfo('Asia/Seoul')).isoformat()} {min(offset + args.chunk, len(files))}/{len(files)} inputs; batch {wall:.3f}s", flush=True)
    summary = {
        'status_counts': dict(collections.Counter(r['status'] for r in rows)),
        'match_found': sum(r['match_found'] == 'true' for r in rows),
        'different_found': sum(r['different_found'] == 'true' for r in rows),
        'completion_counts': dict(collections.Counter(r['completion'] for r in rows)),
        'wall_seconds': sum(b['wall_seconds'] for b in manifest['batches']),
    }
    (args.out / 'summary.json').write_text(json.dumps(summary, indent=2) + '\n')
    print(json.dumps(summary, indent=2))
    return 0 if all(r['status'] == 'MATCH_COMPLETE' for r in rows) else 1


if __name__ == '__main__':
    raise SystemExit(main())
