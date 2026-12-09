#!/usr/bin/env python3
"""Freeze the running 30-minute CRC sweep for Section 4.3.2 without touching it.

Only published files of the run are read; no experiment is launched, stopped,
resumed, or changed. The population, specification, and translator are checked
against the termination snapshot so that both subsections describe one input.
"""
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
RUN = ROOT / 'sweeps/confluence-full-30m-20261205-153147'
TERMINATION = PAPER / 'data/2026-12-06-134552'
TOOL = 'mfe'
VERDICTS = ('YES', 'NO', 'MAYBE', 'TIMEOUT', 'RESOURCE_LIMIT', 'ERROR',
            'DEGENERATE', 'HARNESS_TIMEOUT')
JOB_FIELDS = ['representative', 'kind', 'ctrs_rules', 'members', 'verdict',
              'normalized', 'chc', 'seconds', 'wall_seconds', 'finished_at']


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


def consistent_results():
    """results.tsv and progress.json from the same publication, as in
    capture_measurements.py: counters agree and the bytes are stable."""
    for _ in range(30):
        result_bytes = (RUN / 'results.tsv').read_bytes()
        progress_bytes = (RUN / 'progress.json').read_bytes()
        if result_bytes != (RUN / 'results.tsv').read_bytes():
            continue
        rows, progress = parse(result_bytes), json.loads(progress_bytes)
        counts = Counter(r['verdict'] for r in rows)
        if (len(rows) == progress['completed']
                and all(counts[v] == progress['per_tool'][TOOL][v] for v in VERDICTS)):
            return result_bytes, rows, progress_bytes, progress
    raise RuntimeError('Could not capture mutually consistent results and progress.')


def job_record(index, row, members):
    """The job's own result and the CLI rows behind it: the representative
    measured once, every other member recorded as its copy."""
    result = json.loads((RUN / f'tools/{TOOL}/jobs/{index:04d}/result.json').read_text())
    assert (result['symbol'], result['verdict'], result['finished_at']) == \
        (row['symbol'], row['verdict'], row['finished_at']), row
    stats = dict(field.split('=', 1) for field in result['stats'].split())
    assert int(stats['members']) == len(members)
    cli = [line.split('\t') for line in
           (RUN / result['attempt'] / 'confluence.tsv').read_text().splitlines()]
    assert {fields[0] for fields in cli} == set(members) and len(cli) == len(members)
    for fields in cli:
        assert fields[1].split()[0] == row['verdict'], (fields, row)
        assert fields[4:] == ([] if fields[0] == members[0] else ['=' + members[0]])
    return stats


def main():
    term_meta = json.loads((TERMINATION / 'metadata.json').read_text())
    definitions_bytes = (TERMINATION / 'definitions.tsv').read_bytes()
    assert digest(definitions_bytes) == term_meta['definitions_sha256']
    definitions = {d['symbol']: d for d in parse(definitions_bytes)}

    manifest_bytes = (RUN / 'manifest.json').read_bytes()
    manifest = {f['path']: f['sha256'] for f in json.loads(manifest_bytes)['files']}
    for path, sha in manifest.items():
        assert digest(Path(path).read_bytes()) == sha, path
    assert manifest[str(RUN / 'bin/spectec')] == term_meta['artifacts']['translator']['sha256']
    spec = {p: s for p, s in manifest.items() if p.startswith(str(RUN / 'spec') + '/')}
    assert spec == {str(RUN / 'spec' / s['path']): s['sha256'] for s in term_meta['spec_files']}

    config_bytes = (RUN / 'config.json').read_bytes()
    config = json.loads(config_bytes)
    groups_bytes = (RUN / 'groups.json').read_bytes()
    groups = json.loads(groups_bytes)
    assert list(config['tools']) == [TOOL] and list(groups) == config['symbols']
    assert all(members[0] == rep for rep, members in groups.items())
    members = [m for group in groups.values() for m in group]
    assert sorted(members) == sorted(definitions)
    assert all(definitions[m]['ctrs_rules'] == definitions[rep]['ctrs_rules']
               for rep, group in groups.items() for m in group)

    result_bytes, rows, progress_bytes, progress = consistent_results()
    cutoff = datetime.now(ZoneInfo('Asia/Seoul'))
    assert progress['total'] == len(groups)
    assert len({r['symbol'] for r in rows}) == len(rows)
    index = {rep: i for i, rep in enumerate(config['symbols'])}
    jobs = []
    for row in rows:
        rep = row['symbol']
        assert row['tool'] == TOOL and row['verdict'] in VERDICTS
        stats = job_record(index[rep], row, groups[rep])
        jobs.append(dict(representative=rep, kind=definitions[rep]['kind'],
                         ctrs_rules=definitions[rep]['ctrs_rules'],
                         members=len(groups[rep]), verdict=row['verdict'],
                         normalized=stats['normalized'], chc=stats['chc'],
                         seconds=row['seconds'], wall_seconds=row['wall_seconds'],
                         finished_at=row['finished_at']))

    out = PAPER / 'data' / cutoff.strftime('confluence-%Y-%m-%d-%H%M%S')
    out.mkdir(exist_ok=False)
    (out / 'definitions.tsv').write_bytes(definitions_bytes)
    (out / 'confluence.tsv').write_bytes(result_bytes)
    (out / 'progress.json').write_bytes(progress_bytes)
    (out / 'groups.json').write_bytes(groups_bytes)
    (out / 'config.json').write_bytes(config_bytes)
    write_tsv(out / 'jobs.tsv', JOB_FIELDS, jobs)
    events = [json.loads(line) for line in
              (RUN / 'worker-events.jsonl').read_text().splitlines()]
    tools = {name: next(sha for path, sha in manifest.items() if path.endswith(name))
             for name in ['tools/maude/maude', 'mfe/src/mfe.maude',
                          'mfe/src/FM/full-maude351.maude', 'mfe/src/CRChC/crchc3u.maude']}
    meta = dict(
        run=str(RUN.relative_to(ROOT)), cutoff=cutoff.isoformat(timespec='seconds'),
        run_started_at=config['started_at'], progress_updated_at=progress['updated_at'],
        state=progress['state'], recorded_jobs=len(rows), planned_jobs=progress['total'],
        recorded_definitions=sum(j['members'] for j in jobs), definitions=len(definitions),
        checker_limit_seconds=config['timeout_seconds'], load_allowance_seconds=240,
        job_wall_seconds=config['job_wall_seconds'], max_parallel=config['max_parallel'],
        queue='relations by decreasing slice size, then functions in a seeded random order',
        queue_seed=config['queue_seed'],
        normalization=('MAYBE/TIMEOUT/ERROR retried on up to three normalized slices, each '
                       'with its own checker limit; a slice equal to the original is not '
                       'rechecked; a YES from CRC and ChC replaces the original verdict, '
                       'otherwise the original verdict is reported'),
        requeued_after_resource_limit=[e for e in events if e['at'] <= cutoff.isoformat(timespec='seconds')],
        running_at_cutoff=sorted(s['symbol'] for s in progress['slots'].values()
                                 if s.get('state') == 'running'),
        tools=tools, translator_sha256=manifest[str(RUN / 'bin/spectec')],
        spec_sha256=term_meta['spec_sha256'], termination_snapshot=str(TERMINATION.relative_to(ROOT)),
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
        'The population, specification, and translator equal the termination snapshot '
        f"{meta['termination_snapshot']} (hashes checked); every manifest hash was checked.\n"
        'Definitions with byte-identical analysis slices share one check (groups.json);\n'
        'each recorded job was checked against its CLI rows: one measured row, the others copies.\n'
        'confluence.tsv, progress.json, groups.json, config.json are intact copies from the run;\n'
        'jobs.tsv adds each job\'s normalization strategy, ChC verdict, and group size from result.json.\n'
        'Jobs requeued by the memory monitor have no verdict and remain pending.\n'
        'The capture did not launch, stop, resume, or change any experiment.\n'
        'Regenerate the figure inputs (from the repository root):\n'
        f"  TZ=Asia/Seoul python3 paper/scripts/render_confluence_figures.py --data {out.relative_to(ROOT)}\n")
    print(json.dumps(dict(cutoff=meta['cutoff'], recorded_jobs=len(rows),
                          recorded_definitions=meta['recorded_definitions'],
                          verdicts=Counter(j['verdict'] for j in jobs)), indent=2))
    print('Snapshot directory:', out.relative_to(ROOT))


if __name__ == '__main__':
    main()
