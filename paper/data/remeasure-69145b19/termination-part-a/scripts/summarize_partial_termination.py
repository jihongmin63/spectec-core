#!/usr/bin/env python3
"""Summarize a stopped (partial) termination_full.py run against the paper verdicts.

Writes into OUT:
  comparison-paper.tsv   every (symbol, tool) target pair: paper verdict, new verdict or '-'
  remaining.tsv          pairs without a result, with the attempt history at stop time
  partial-summary.json   counts (tool verdicts and RESOURCE_LIMIT kept apart)
"""
import argparse, collections, csv, json
from pathlib import Path

TOOLS = ['aprove', 'natt', 'nattpp', 'muterm', 'nti', 'mint']
UNPROVEN = {'TIMEOUT', 'MAYBE'}


def read_tsv(path):
    with open(path, newline='') as handle:
        return list(csv.DictReader(handle, delimiter='\t'))


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('run', type=Path)
    parser.add_argument('--paper', type=Path, required=True, help='paper termination.tsv')
    parser.add_argument('--kinds', type=Path, required=True, help='changeset.tsv (symbol, kind)')
    parser.add_argument('out', type=Path)
    args = parser.parse_args()

    config = json.loads((args.run/'config.json').read_text())
    symbols = config['symbols']
    kinds = {row['symbol']: row['kind'] for row in read_tsv(args.kinds)}
    paper = {(row['symbol'], row['tool']): row['verdict'] for row in read_tsv(args.paper)}
    new = {(row['symbol'], row['tool']): row for row in read_tsv(args.run/'results.tsv')}
    assert len(new) == len(read_tsv(args.run/'results.tsv')), 'duplicate result rows'

    args.out.mkdir(parents=True, exist_ok=True)
    comparison, remaining = [], []
    for symbol in symbols:
        for tool in TOOLS:
            key = (symbol, tool)
            old = paper.get(key, '-')
            if key in new:
                verdict = new[key]['verdict']
                comparison.append([symbol, kinds[symbol], tool, old, verdict,
                                   'same' if verdict == old else 'differs'])
                continue
            comparison.append([symbol, kinds[symbol], tool, old, '-', 'pending'])
            index = symbols.index(symbol)
            jobs = args.run/'tools'/tool/'jobs'/f'{index:04d}'
            attempts = sorted(jobs.glob('attempt-*')) if jobs.exists() else []
            limited = preempted = interrupted = 0
            peaks = []
            for attempt in attempts:
                limit = attempt/'resource-limit.json'
                if limit.exists():
                    record = json.loads(limit.read_text())
                    if record['detail'].get('preempted'):
                        preempted += 1
                    else:
                        limited += 1
                    peaks.append(record.get('peak_rss_bytes') or 0)
                elif (attempt/'interrupted.json').exists():
                    interrupted += 1
            remaining.append([symbol, kinds[symbol], tool, old, len(attempts), limited, preempted,
                              interrupted, f'{max(peaks)/2**30:.1f}' if peaks else '-'])

    with open(args.out/'comparison-paper.tsv', 'w', newline='') as handle:
        writer = csv.writer(handle, delimiter='\t', lineterminator='\n')
        writer.writerow(['symbol', 'kind', 'tool', 'paper_verdict', 'new_verdict', 'status'])
        writer.writerows(comparison)
    with open(args.out/'remaining.tsv', 'w', newline='') as handle:
        writer = csv.writer(handle, delimiter='\t', lineterminator='\n')
        writer.writerow(['symbol', 'kind', 'tool', 'paper_verdict', 'attempts', 'resource_limit_attempts',
                         'preempted_attempts', 'interrupted_at_stop', 'max_cancel_rss_gib'])
        writer.writerows(remaining)

    per_tool = {tool: collections.Counter(row['verdict'] for key, row in new.items() if key[1] == tool)
                for tool in TOOLS}
    statuses = collections.Counter(row[5] for row in comparison)
    transitions = collections.Counter(f'{row[3]}->{row[4]}' for row in comparison if row[5] == 'differs')
    proven = sorted({symbol for (symbol, tool), row in new.items() if row['verdict'] in ('YES', 'NO')})
    summary = dict(
        state=json.loads((args.run/'progress.json').read_text())['state'],
        target_symbols=len(symbols), tools=TOOLS, target_pairs=len(symbols)*len(TOOLS),
        recorded_pairs=len(new), pending_pairs=len(remaining),
        recorded_by_kind=dict(collections.Counter(kinds[s] for s, _ in new)),
        verdicts_by_tool={tool: dict(counter) for tool, counter in per_tool.items()},
        verdict_totals=dict(sum(per_tool.values(), collections.Counter())),
        unproven_recorded=sum(1 for row in new.values() if row['verdict'] in UNPROVEN),
        resource_limit_recorded=sum(1 for row in new.values() if row['verdict'] == 'RESOURCE_LIMIT'),
        symbols_with_yes_or_no=proven,
        comparison_status=dict(statuses), changed_transitions=dict(transitions),
        pending_with_resource_limit_attempts=sum(1 for row in remaining if row[5] > 0),
        pending_interrupted_at_stop=[f'{row[2]}:{row[0]}' for row in remaining if row[7] > 0],
    )
    (args.out/'partial-summary.json').write_text(json.dumps(summary, indent=2, ensure_ascii=False) + '\n')
    print(json.dumps(summary, indent=2, ensure_ascii=False))


if __name__ == '__main__':
    main()
