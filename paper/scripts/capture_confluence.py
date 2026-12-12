#!/usr/bin/env python3
"""Freeze a running or finished CRC sweep for Section 4.3.2 without touching it.

Only published files of the run are read; no experiment is launched, stopped,
resumed, or changed. The population and specification are checked against the
termination snapshot so that both subsections describe one input. The
translator binary may differ (the confluence run uses the AL build, the
termination run the frozen pre-AL build): both hashes are recorded, with
whether they match.

The run's normalization mode is read from the run itself, not assumed: its
job command and the confluence_job.py copy it executes. In a direct-CRC run
every job must report the original slice's verdict (``normalized=-``).
"""
import argparse
import csv
import hashlib
import io
import json
from collections import Counter
from datetime import datetime
from pathlib import Path
from zoneinfo import ZoneInfo

PAPER = Path(__file__).resolve().parents[1]
ROOT = PAPER.parent
DEFAULT_RUN = ROOT / 'sweeps/confluence-direct-30m-20261210-155810'
DEFAULT_TERMINATION = PAPER / 'data/2026-12-06-134552'
TOOL = 'mfe'
VERDICTS = ('YES', 'NO', 'MAYBE', 'TIMEOUT', 'RESOURCE_LIMIT', 'ERROR',
            'DEGENERATE', 'HARNESS_TIMEOUT')
JOB_FIELDS = ['representative', 'kind', 'ctrs_rules', 'members', 'verdict',
              'normalized', 'chc', 'seconds', 'wall_seconds', 'finished_at']


DIRECT, RETRY = 'direct', 'retry'
NORMALIZATION = {
    DIRECT: ('none: each distinct slice is checked once by CRC and ChC as translated '
             '(direct CRC); no normalization retries'),
    RETRY: ('MAYBE/TIMEOUT/ERROR retried on up to three normalized slices, each '
            'with its own checker limit; a slice equal to the original is not '
            'rechecked; a YES from CRC and ChC replaces the original verdict, '
            'otherwise the original verdict is reported'),
}


def rel(path):
    """[path] relative to the repository when inside it, absolute otherwise."""
    path = Path(path).resolve()
    try:
        return str(path.relative_to(ROOT))
    except ValueError:
        return str(path)


def normalization_mode(run, command):
    """direct or retry, from the run's own job command and job script. An
    explicit flag decides; without one the default belongs to the script's
    generation: the harness defining --normalize (opt-in) checks directly,
    the earlier one defining --no-normalize (opt-out) retried."""
    if '--normalize' in command:
        return RETRY
    if '--no-normalize' in command:
        return DIRECT
    script = Path(next(a for a in command if a.endswith('confluence_job.py')))
    if not script.is_absolute():
        script = run / script
    source = script.read_text()
    if "add_argument('--normalize'" in source:
        return DIRECT
    if "add_argument('--no-normalize'" in source:
        return RETRY
    raise ValueError(f'Cannot tell the normalization mode of {script}')


def digest(data):
    return hashlib.sha256(data).hexdigest()


def parse(data):
    return list(csv.DictReader(io.StringIO(data.decode()), delimiter='\t'))


def write_tsv(path, columns, rows):
    with path.open('w', newline='') as stream:
        writer = csv.DictWriter(stream, fieldnames=columns, delimiter='\t',
                                lineterminator='\n')
        writer.writeheader()
        writer.writerows(rows)


def consistent_results(run):
    """results.tsv and progress.json from the same publication, as in
    capture_measurements.py: counters agree and the bytes are stable."""
    for _ in range(30):
        result_bytes = (run / 'results.tsv').read_bytes()
        progress_bytes = (run / 'progress.json').read_bytes()
        if result_bytes != (run / 'results.tsv').read_bytes():
            continue
        rows, progress = parse(result_bytes), json.loads(progress_bytes)
        counts = Counter(r['verdict'] for r in rows)
        if (len(rows) == progress['completed']
                and all(counts[v] == progress['per_tool'][TOOL][v] for v in VERDICTS)):
            return result_bytes, rows, progress_bytes, progress
    raise RuntimeError('Could not capture mutually consistent results and progress.')


def job_record(run, index, row, members):
    """The job's own result and the CLI rows behind it: the representative
    measured once, every other member recorded as its copy."""
    result = json.loads((run / f'tools/{TOOL}/jobs/{index:04d}/result.json').read_text())
    assert (result['symbol'], result['verdict'], result['finished_at']) == \
        (row['symbol'], row['verdict'], row['finished_at']), row
    if row['verdict'] == 'RESOURCE_LIMIT':
        # The memory monitor stopped the check: the CLI wrote no rows, and the
        # monitor's reason sits beside them. Not a checker verdict.
        assert result['stats'] == '-' and (run / result['attempt'] / 'resource-limit.json').exists(), row
        return dict(normalized='-', chc='-', members=str(len(members)))
    stats = dict(field.split('=', 1) for field in result['stats'].split())
    assert int(stats['members']) == len(members)
    cli = [line.split('\t') for line in
           (run / result['attempt'] / 'confluence.tsv').read_text().splitlines()]
    assert {fields[0] for fields in cli} == set(members) and len(cli) == len(members)
    for fields in cli:
        assert fields[1].split()[0] == row['verdict'], (fields, row)
        assert fields[4:] == ([] if fields[0] == members[0] else ['=' + members[0]])
    return stats


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--run', type=Path, default=DEFAULT_RUN, help='confluence run directory')
    parser.add_argument('--termination', type=Path, default=DEFAULT_TERMINATION,
                        help='termination snapshot the population and specification must match')
    parser.add_argument('--out', type=Path,
                        help='snapshot directory to create (default paper/data/confluence-<KST cutoff>)')
    args = parser.parse_args(argv)
    run, termination = args.run.resolve(), args.termination.resolve()

    term_meta = json.loads((termination / 'metadata.json').read_text())
    definitions_bytes = (termination / 'definitions.tsv').read_bytes()
    assert digest(definitions_bytes) == term_meta['definitions_sha256']
    definitions = {d['symbol']: d for d in parse(definitions_bytes)}

    manifest_bytes = (run / 'manifest.json').read_bytes()
    manifest_json = json.loads(manifest_bytes)
    manifest = {f['path']: f['sha256'] for f in manifest_json['files']}
    for path, sha in manifest.items():
        assert digest(Path(path).read_bytes()) == sha, path
    spec = {p: s for p, s in manifest.items() if p.startswith(str(run / 'spec') + '/')}
    assert spec == {str(run / 'spec' / s['path']): s['sha256'] for s in term_meta['spec_files']}
    translator_sha256 = manifest[str(run / 'bin/spectec')]
    termination_translator_sha256 = term_meta['artifacts']['translator']['sha256']

    config_bytes = (run / 'config.json').read_bytes()
    config = json.loads(config_bytes)
    mode = normalization_mode(run, config['tools'][TOOL]['command'])
    groups_bytes = (run / 'groups.json').read_bytes()
    groups = json.loads(groups_bytes)
    assert list(config['tools']) == [TOOL] and list(groups) == config['symbols']
    assert all(members[0] == rep for rep, members in groups.items())
    members = [m for group in groups.values() for m in group]
    assert sorted(members) == sorted(definitions)
    assert all(definitions[m]['ctrs_rules'] == definitions[rep]['ctrs_rules']
               for rep, group in groups.items() for m in group)

    result_bytes, rows, progress_bytes, progress = consistent_results(run)
    cutoff = datetime.now(ZoneInfo('Asia/Seoul'))
    assert progress['total'] == len(groups)
    assert len({r['symbol'] for r in rows}) == len(rows)
    index = {rep: i for i, rep in enumerate(config['symbols'])}
    jobs = []
    for row in rows:
        rep = row['symbol']
        assert row['tool'] == TOOL and row['verdict'] in VERDICTS
        stats = job_record(run, index[rep], row, groups[rep])
        if mode == DIRECT:
            assert stats['normalized'] == '-', (rep, 'normalized verdict in a direct-CRC run')
        jobs.append(dict(representative=rep, kind=definitions[rep]['kind'],
                         ctrs_rules=definitions[rep]['ctrs_rules'],
                         members=len(groups[rep]), verdict=row['verdict'],
                         normalized=stats['normalized'], chc=stats['chc'],
                         seconds=row['seconds'], wall_seconds=row['wall_seconds'],
                         finished_at=row['finished_at']))

    out = (args.out or PAPER / 'data' / cutoff.strftime('confluence-%Y-%m-%d-%H%M%S')).resolve()
    out.mkdir(parents=True, exist_ok=False)
    (out / 'definitions.tsv').write_bytes(definitions_bytes)
    (out / 'confluence.tsv').write_bytes(result_bytes)
    (out / 'progress.json').write_bytes(progress_bytes)
    (out / 'groups.json').write_bytes(groups_bytes)
    (out / 'config.json').write_bytes(config_bytes)
    write_tsv(out / 'jobs.tsv', JOB_FIELDS, jobs)
    events_path = run / 'worker-events.jsonl'
    events = ([json.loads(line) for line in events_path.read_text().splitlines() if line]
              if events_path.exists() else [])
    tools = {name: next(sha for path, sha in manifest.items() if path.endswith(name))
             for name in ['tools/maude/maude', 'mfe/src/mfe.maude',
                          'mfe/src/FM/full-maude351.maude', 'mfe/src/CRChC/crchc3u.maude']}
    meta = dict(
        run=rel(run), cutoff=cutoff.isoformat(timespec='seconds'),
        run_started_at=config['started_at'], progress_updated_at=progress['updated_at'],
        state=progress['state'], recorded_jobs=len(rows), planned_jobs=progress['total'],
        recorded_definitions=sum(j['members'] for j in jobs), definitions=len(definitions),
        checker_limit_seconds=config['timeout_seconds'], load_allowance_seconds=240,
        job_wall_seconds=config['job_wall_seconds'], max_parallel=config['max_parallel'],
        queue='relations by decreasing slice size, then functions in a seeded random order',
        queue_seed=config['queue_seed'],
        normalization_mode=mode, normalization=NORMALIZATION[mode],
        requeued_after_resource_limit=[e for e in events if e['at'] <= cutoff.isoformat(timespec='seconds')],
        running_at_cutoff=sorted(s['symbol'] for s in progress['slots'].values()
                                 if s.get('state') == 'running'),
        tools=tools, translator_sha256=translator_sha256,
        termination_translator_sha256=termination_translator_sha256,
        translator_matches_termination=translator_sha256 == termination_translator_sha256,
        run_git_commit=manifest_json.get('git_commit'),
        spec_sha256=term_meta['spec_sha256'], termination_snapshot=rel(termination),
        manifest_sha256=digest(manifest_bytes), definitions_sha256=digest(definitions_bytes),
        results_sha256=digest(result_bytes), progress_sha256=digest(progress_bytes),
        groups_sha256=digest(groups_bytes), config_sha256=digest(config_bytes),
        jobs_sha256=digest((out / 'jobs.tsv').read_bytes()))
    (out / 'metadata.json').write_text(json.dumps(meta, indent=2) + '\n')
    (out / 'README.txt').write_text(
        f"MFE CRC snapshot for Section 4.3.2: {meta['cutoff']} (KST).\n"
        f"Source run: {meta['run']} (started {meta['run_started_at']}, state {meta['state']}).\n"
        f"Progress publication: {meta['progress_updated_at']}.\n"
        f"Recorded: {len(rows)}/{progress['total']} distinct slices, covering "
        f"{meta['recorded_definitions']}/{len(definitions)} definitions.\n"
        'The population and specification equal the termination snapshot '
        f"{meta['termination_snapshot']} (hashes checked); every manifest hash was checked.\n"
        f"Translator {translator_sha256[:12]} "
        + ('equals' if meta['translator_matches_termination'] else 'differs from')
        + f" the termination run's {termination_translator_sha256[:12]} (metadata.json).\n"
        f"Normalization: {mode} -- {NORMALIZATION[mode]}.\n"
        'Definitions with byte-identical analysis slices share one check (groups.json);\n'
        'each recorded job was checked against its CLI rows: one measured row, the others copies.\n'
        'confluence.tsv, progress.json, groups.json, config.json are intact copies from the run;\n'
        'jobs.tsv adds each job\'s normalization strategy, ChC verdict, and group size from result.json.\n'
        'Jobs requeued by the memory monitor have no verdict and remain pending.\n'
        'The capture did not launch, stop, resume, or change any experiment.\n'
        'Regenerate the figure inputs (from the repository root):\n'
        f"  TZ=Asia/Seoul python3 paper/scripts/render_confluence_figures.py --data {rel(out)}\n")
    print(json.dumps(dict(cutoff=meta['cutoff'], recorded_jobs=len(rows),
                          recorded_definitions=meta['recorded_definitions'],
                          normalization_mode=mode,
                          translator_matches_termination=meta['translator_matches_termination'],
                          verdicts=Counter(j['verdict'] for j in jobs)), indent=2))
    print('Snapshot directory:', rel(out))
    return out


if __name__ == '__main__':
    main()
