#!/usr/bin/env python3
"""Check termination verdicts against the rule "peak RSS >= 32 GiB means RESOURCE_LIMIT".

The harness itself does not use this rule: its memory guard (system_watchdog) stops the largest job
when the host runs short of memory, so the RSS at which a job is stopped depends on the host and on
what else runs. This script applies the fixed 32 GiB (2**30 bytes) threshold to recorded rows.

rule_verdict:
  RESOURCE_LIMIT          peak RSS >= 32 GiB (whatever the harness recorded)
  STOPPED_BELOW_32GIB     harness recorded RESOURCE_LIMIT, but the recorded peak RSS is below 32 GiB
  <harness verdict>       otherwise

Writes into OUT:
  rss-32gib-check.tsv        every pair of the run, with the paper row of the same pair
  paper-rss-32gib-check.tsv  every paper row (whole corpus) whose rule_verdict differs from its verdict
  rss-32gib-summary.json     counts
"""
import argparse, collections, csv, json
from pathlib import Path

THRESHOLD = 32 * 2**30


def read_tsv(path):
    with open(path, newline='') as handle:
        return list(csv.DictReader(handle, delimiter='\t'))


def rss(row):
    value = (row or {}).get('peak_rss_bytes')
    return int(value) if value not in (None, '', 'None') else None


def rule(row):
    peak = rss(row)
    if peak is not None and peak >= THRESHOLD:
        return 'RESOURCE_LIMIT'
    if row['verdict'] == 'RESOURCE_LIMIT':
        return 'STOPPED_BELOW_32GIB'
    return row['verdict']


def gib(peak):
    return f'{peak / 2**30:.1f}' if peak is not None else '-'


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('run', type=Path)
    parser.add_argument('--paper', type=Path, required=True, help='paper termination.tsv')
    parser.add_argument('out', type=Path)
    args = parser.parse_args()

    new = read_tsv(args.run/'results.tsv')
    paper_rows = read_tsv(args.paper)
    paper = {(row['symbol'], row['tool']): row for row in paper_rows}

    rows, counts = [], collections.Counter()
    for row in new:
        old = paper.get((row['symbol'], row['tool']))
        new_rule = rule(row)
        old_rule = rule(old) if old else '-'
        rows.append([row['symbol'], row['tool'], row['verdict'], gib(rss(row)), new_rule,
                     old['verdict'] if old else '-', gib(rss(old)), old_rule])
        counts[f'run:{row["verdict"]}->{new_rule}'] += 1
        counts[f'paper:{old["verdict"] if old else "-"}->{old_rule}'] += 1
        counts['rule_same_as_paper_rule' if new_rule == old_rule else 'rule_differs_from_paper_rule'] += 1

    header = ['symbol', 'tool', 'verdict', 'peak_rss_gib', 'rule_verdict',
              'paper_verdict', 'paper_peak_rss_gib', 'paper_rule_verdict']
    with open(args.out/'rss-32gib-check.tsv', 'w', newline='') as handle:
        writer = csv.writer(handle, delimiter='\t', lineterminator='\n')
        writer.writerow(header)
        writer.writerows(rows)

    paper_changed = [row for row in paper_rows if rule(row) != row['verdict']]
    with open(args.out/'paper-rss-32gib-check.tsv', 'w', newline='') as handle:
        writer = csv.writer(handle, delimiter='\t', lineterminator='\n')
        writer.writerow(['symbol', 'tool', 'verdict', 'peak_rss_gib', 'rule_verdict'])
        for row in paper_changed:
            writer.writerow([row['symbol'], row['tool'], row['verdict'], gib(rss(row)), rule(row)])

    summary = dict(
        threshold_bytes=THRESHOLD,
        run_rows=len(new),
        run_rule_changes=sum(1 for row in new if rule(row) != row['verdict']),
        run_transitions={k[4:]: v for k, v in sorted(counts.items()) if k.startswith('run:')},
        paper_same_pairs_transitions={k[6:]: v for k, v in sorted(counts.items()) if k.startswith('paper:')},
        rule_same_as_paper_rule=counts['rule_same_as_paper_rule'],
        rule_differs_from_paper_rule=counts['rule_differs_from_paper_rule'],
        paper_corpus_rows=len(paper_rows),
        paper_corpus_rule_changes=len(paper_changed),
        paper_corpus_transitions=dict(sorted(collections.Counter(
            f'{row["tool"]}:{row["verdict"]}->{rule(row)}' for row in paper_changed).items())),
    )
    (args.out/'rss-32gib-summary.json').write_text(json.dumps(summary, indent=2) + '\n')
    print(json.dumps(summary, indent=2))


if __name__ == '__main__':
    main()
