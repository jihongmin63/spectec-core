#!/usr/bin/env python3
"""Freeze a consistent published sweep snapshot without touching the running experiment."""
import argparse
import copy
import csv
import hashlib
import io
import json
from collections import Counter, defaultdict
from datetime import datetime
from pathlib import Path
from zoneinfo import ZoneInfo

PAPER = Path(__file__).resolve().parents[1]
ROOT = PAPER.parent
TOOLS = ['aprove', 'natt', 'nattpp', 'muterm', 'nti', 'mint']
VERDICTS = ['YES', 'NO', 'MAYBE', 'TIMEOUT', 'RESOURCE_LIMIT', 'ERROR', 'DEGENERATE', 'HARNESS_TIMEOUT']


def digest(data):
    return hashlib.sha256(data).hexdigest()


def parse(data):
    return list(csv.DictReader(io.StringIO(data.decode()), delimiter='\t'))


def write_tsv(path, columns, rows):
    with path.open('w', newline='') as stream:
        writer = csv.DictWriter(stream, fieldnames=columns, delimiter='\t', lineterminator='\n')
        writer.writeheader()
        writer.writerows(rows)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--previous', type=Path, default=PAPER / 'data/2026-12-05-143657')
    args = parser.parse_args()
    previous = args.previous.resolve()
    meta = json.loads((previous / 'metadata.json').read_text())
    run = ROOT / meta['run']
    definitions_bytes = (previous / 'definitions.tsv').read_bytes()
    assert digest(definitions_bytes) == meta['definitions_sha256']
    definitions = parse(definitions_bytes)
    by_symbol = {r['symbol']: r for r in definitions}
    config_bytes = (run / 'config.json').read_bytes()
    config = json.loads(config_bytes)
    assert set(config['symbols']) == set(by_symbol)
    assert set(config['tools']) == set(TOOLS)
    sizes = dict(line.split('\t') for line in (run / 'symbols.tsv').read_text().splitlines())
    assert all(sizes[r['symbol']] == r['ctrs_rules'] for r in definitions)
    assert digest((run / 'manifest.json').read_bytes()) == meta['run_manifest_sha256']
    for artifact in meta['artifacts'].values():
        assert digest((ROOT / artifact['path']).read_bytes()) == artifact['sha256']
    for source in meta['spec_files']:
        assert digest((run / 'spec' / source['path']).read_bytes()) == source['sha256']

    # The publisher atomically replaces progress.json before results.tsv.
    # Accept only matching counters, with unchanged result bytes around the read.
    for _ in range(30):
        result_bytes = (run / 'results.tsv').read_bytes()
        progress_bytes = (run / 'progress.json').read_bytes()
        if result_bytes != (run / 'results.tsv').read_bytes():
            continue
        rows, progress = parse(result_bytes), json.loads(progress_bytes)
        if len(rows) != progress['completed']:
            continue
        counters = {tool: Counter(r['verdict'] for r in rows if r['tool'] == tool) for tool in TOOLS}
        if all(all(counters[t][v] == progress['per_tool'][t][v] for v in VERDICTS) for t in TOOLS):
            break
    else:
        raise RuntimeError('Could not capture mutually consistent published results and progress.')
    cutoff = datetime.now(ZoneInfo('Asia/Seoul'))
    assert len(rows) == len({(r['symbol'], r['tool']) for r in rows})
    assert len(definitions) * len(TOOLS) == progress['total']
    assert all(r['symbol'] in by_symbol and r['tool'] in TOOLS and r['verdict'] in VERDICTS for r in rows)
    assert all(r['finished_at'] <= cutoff.isoformat(timespec='seconds') for r in rows)
    out = PAPER / 'data' / cutoff.strftime('%Y-%m-%d-%H%M%S')
    out.mkdir(exist_ok=False)
    (out / 'definitions.tsv').write_bytes(definitions_bytes)
    (out / 'termination.tsv').write_bytes(result_bytes)
    (out / 'progress.json').write_bytes(progress_bytes)
    (out / 'config.json').write_bytes(config_bytes)
    meta = copy.deepcopy(meta)
    meta.update(cutoff=cutoff.isoformat(timespec='seconds'), recorded_rows=len(rows),
                results_sha256=digest(result_bytes), progress_updated_at=progress['updated_at'],
                progress_sha256=digest(progress_bytes), config_sha256=digest(config_bytes),
                previous_snapshot=str(previous.relative_to(ROOT)),
                figure_time_fields={'3': 'seconds', '5': 'wall_seconds', '6': 'wall_seconds'})
    meta['yes_elapsed_over_limit'] = [r for r in rows if r['verdict'] == 'YES'
                                    and float(r['seconds']) > meta['checker_limit_seconds']]
    (out / 'metadata.json').write_text(json.dumps(meta, indent=2) + '\n')
    result_map = {(r['symbol'], r['tool']): r for r in rows}
    symbols = [dict(symbol=d['symbol'], kind=d['kind'],
                    **{t: result_map.get((d['symbol'], t), {}).get('verdict', '미측정') for t in TOOLS})
               for d in definitions]
    write_tsv(out / 'symbol-verdicts.tsv', ['symbol', 'kind', *TOOLS], symbols)
    counts, matrix = [], []
    for kind, title in [('function', 'Functions'), ('relation', 'Relations')]:
        population = [r for r in symbols if r['kind'] == kind]
        for tool in TOOLS:
            c = Counter(r[tool] for r in population)
            counts.append(dict(kind=kind, total=len(population), tool=tool,
                               YES=c['YES'], MAYBE=c['MAYBE'], NO=c['NO'],
                               other=sum(c[v] for v in VERDICTS if v not in ['YES', 'MAYBE', 'NO']),
                               pending=c['미측정']))
        ordered = sorted(population, key=lambda r: (-sum(r[t] == 'YES' for t in TOOLS),
                                                     tuple(r[t] != 'YES' for t in TOOLS), r['symbol']))
        for position, r in enumerate(ordered, 1):
            matrix.append(dict(kind=title, position=position, symbol=r['symbol'],
                               **{t: ('Pending' if r[t] == '미측정' else
                                      r[t] if r[t] in ['YES', 'MAYBE', 'NO'] else 'Other') for t in TOOLS}))
    write_tsv(out / 'verdict-counts.tsv', ['kind', 'total', 'tool', 'YES', 'MAYBE', 'NO', 'other', 'pending'], counts)
    write_tsv(out / 'matrix-order.tsv', ['kind', 'position', 'symbol', *TOOLS], matrix)
    tool_counts = []
    for tool in TOOLS:
        c = counters[tool]
        tool_counts.append(dict(tool=tool, completed=sum(c.values()), YES=c['YES'], MAYBE=c['MAYBE'],
                                NO=c['NO'], 기타=sum(c[v] for v in VERDICTS if v not in ['YES', 'MAYBE', 'NO']),
                                pending=len(definitions)-sum(c.values())))
    write_tsv(out / 'tool-counts.tsv', ['tool', 'completed', 'YES', 'MAYBE', 'NO', '기타', 'pending'], tool_counts)
    figure_meta = dict(snapshot_kst=meta['cutoff'], source_sweep=meta['run'],
                       selected_results_sha256=meta['results_sha256'], completed=len(rows),
                       planned=progress['total'], functions=sum(d['kind'] == 'function' for d in definitions),
                       relations=sum(d['kind'] == 'relation' for d in definitions), tools=TOOLS,
                       figure_source='paper/scripts/capture_measurements.py',
                       other='All recorded outcomes other than YES, MAYBE, NO; includes TIMEOUT',
                       pending='No published result for the definition/tool pair',
                       files={str((out / name).relative_to(ROOT)): digest((out / name).read_bytes()) for name in
                              ['verdict-counts.tsv', 'symbol-verdicts.tsv', 'matrix-order.tsv', 'tool-counts.tsv']})
    (out / 'figure-metadata.json').write_text(json.dumps(figure_meta, indent=2) + '\n')
    by_definition = defaultdict(list)
    for r in rows:
        by_definition[r['symbol']].append(r)
    rank = {v: i for i, v in enumerate(VERDICTS)}
    best = [min(group, key=lambda r: (rank[r['verdict']], float(r['wall_seconds']), r['tool']))
            for group in by_definition.values()]
    summary = dict(cutoff=meta['cutoff'], progress_updated_at=progress['updated_at'],
                   state=progress['state'], completed=len(rows), planned=progress['total'],
                   remaining=progress['remaining'], completion_percent=round(100*len(rows)/progress['total'], 1),
                   outcomes=dict(Counter(r['verdict'] for r in rows)),
                   best_outcomes=dict(Counter(r['verdict'] for r in best)),
                   union={kind: len({r['symbol'] for r in rows if r['verdict'] == 'YES'
                                    and by_symbol[r['symbol']]['kind'] == kind}) for kind in ['function', 'relation']},
                   categories=progress['categories'], per_tool=progress['per_tool'])
    (out / 'report-summary.json').write_text(json.dumps(summary, indent=2) + '\n')
    (out / 'README.txt').write_text(
        f"Reporting snapshot: {meta['cutoff']} (KST).\nSource run: {meta['run']}\n"
        f"Progress publication: {progress['updated_at']}. State: {progress['state']}.\n"
        f"Recorded: {len(rows)}/{progress['total']}; unrecorded: {progress['remaining']}.\n"
        'termination.tsv is an intact copy of the consolidated results.tsv.\n'
        'Progress counters agree per tool and outcome; the result bytes were stable around capture.\n'
        'The archived definitions, manifest, tool artifacts, translator, and specification hashes were verified.\n'
        'No experiment was launched, stopped, resumed, or changed. Earlier snapshots remain intact.\n'
        'NO is not inferred from TIMEOUT or MAYBE. No source-definition regrouping is performed.\n'
        'The termination figures and tables use this same cutoff; the pipeline figures contain no sweep measurements.\n'
        'The proof-time curves use checker seconds; the best-outcome scatter uses the shortest wall_seconds for its selected verdict.\n'
        'Recorded YES values beyond the checker limit stay in verdict counts but not earlier-time curves.\n'
        'The best-outcome scatter combines all definitions with priority YES > NO > MAYBE > TIMEOUT > RESOURCE_LIMIT > ERROR > DEGENERATE.\n'
        'Each definition has one point; its selected tool and duration remain in best-outcome.tsv.\n'
        'The per-checker scatter uses every recorded wall_seconds value in six panels, combining functions and relations.\n'
        'The verdict matrix is archived from this cutoff and is not included in the manuscript.\n'
        'Missing pairs are omitted, not assigned a timeout or a duration. All observed outcomes remain distinct.\n'
        'tool-proof-differences.json records set comparisons; proof-membership.tsv retains each definition\'s YES membership.\n'
        'An exclusive YES means no other recorded YES at this cutoff; compare coverage before drawing conclusions.\n'
        'Size is the dependency-inclusive CTRS slice rule count before unraveling.\n'
        'The 30-minute CRC experiment has no new result set in this sweep; its paper placeholders are retained.\n'
        'Regenerate all derived figures and tables (from the repository root):\n' + ''.join(
            f'  TZ=Asia/Seoul python3 paper/scripts/{script} --data {out.relative_to(ROOT)}\n'
            for script in ['render_measurements.py', 'render_verdict_matrix.py', 'render_best_outcome.py',
                           'render_tool_outcomes.py']) +
        '  make -C paper\n')
    print(json.dumps({k: v for k, v in summary.items() if k not in ['per_tool', 'categories']}, indent=2))
    print('Snapshot directory:', out.relative_to(ROOT))


if __name__ == '__main__':
    main()
