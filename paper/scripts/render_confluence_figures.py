#!/usr/bin/env python3
"""Render Section 4.3.2's CRC outcomes from one frozen confluence snapshot.

Only derived files are written; no checker or sweep is invoked. Each job's
verdict is expanded to every definition sharing its byte-identical slice, and
every configured definition stays in its kind's denominator.

The paper reports the original slice's verdict only (decision D3). The CLI
records a normalized retry's YES in place of the original verdict. Such a
verdict comes from original-recheck/recheck.tsv when the original slice was
re-measured, and is otherwise shown as Inconclusive.
"""
import argparse
import collections
import hashlib
import json
from pathlib import Path

from render_verification_figures import read_tsv, write_text, write_tsv

PAPER = Path(__file__).resolve().parents[1]
DEFAULT_DATA = PAPER / 'data/confluence-2026-12-07-204454'
STATES = ('YES', 'NO', 'MAYBE', 'TIMEOUT', 'Inconclusive', 'Other', 'Pending')
KINDS = ('function', 'relation')
PINNED_CUTOFF = '2026-12-07T20:44:54+09:00'
PINNED_KINDS = {
    'function': {'population': 795,
                 'counts': {'YES': 64, 'NO': 0, 'MAYBE': 4, 'TIMEOUT': 65,
                            'Inconclusive': 0, 'Other': 0, 'Pending': 662},
                 'upgraded_by_retry': ['$callable_externMethod'],
                 'yes_with_termination_yes': 60,
                 'rule_range': {'YES': [1, 766], 'MAYBE': [46, 55], 'TIMEOUT': [202, 6830]},
                 'maybe': ['$callable_externMethod', '$find_action',
                           '$resolve_constraint', '$split_dataplane_parameters']},
    'relation': {'population': 225,
                 'counts': {'YES': 7, 'NO': 0, 'MAYBE': 3, 'TIMEOUT': 214,
                            'Inconclusive': 0, 'Other': 0, 'Pending': 1},
                 'upgraded_by_retry': [],
                 'yes_with_termination_yes': 6,
                 'rule_range': {'YES': [0, 78], 'MAYBE': [1, 100], 'TIMEOUT': [184, 29491]},
                 'maybe': ['ExternFunctionCall_eval', 'ExternMethodCall_eval',
                           'SwitchLabel_table_ok']}}


def state(verdict):
    return verdict if verdict in STATES else 'Other'


def rechecked_originals(data):
    """Original-slice CRC verdicts re-measured for retried YES records,
    checked against the archived module and MFE output."""
    path = data / 'original-recheck/recheck.tsv'
    if not path.exists():
        return {}
    digest = lambda name: hashlib.sha256((path.parent / name).read_bytes()).hexdigest()
    rows = read_tsv(path)
    assert all(r['slice_sha256'] == digest('module.maude')
               and r['output_sha256'] == digest('output.txt') for r in rows)
    return {r['symbol']: r['original_crc'] for r in rows}


def original_verdict(job, rechecked):
    if job is None:
        return 'Pending'
    if job['normalized'] != '-':
        assert job['verdict'] == 'YES', job
        return rechecked.get(job['representative'], 'Inconclusive')
    return job['verdict']


def main(data):
    meta = json.loads((data / 'metadata.json').read_text())
    for name, key in [('definitions.tsv', 'definitions_sha256'),
                      ('confluence.tsv', 'results_sha256'),
                      ('groups.json', 'groups_sha256'),
                      ('jobs.tsv', 'jobs_sha256')]:
        assert hashlib.sha256((data / name).read_bytes()).hexdigest() == meta[key]
    definitions = read_tsv(data / 'definitions.tsv')
    groups = json.loads((data / 'groups.json').read_text())
    jobs = {j['representative']: j for j in read_tsv(data / 'jobs.tsv')}
    assert len(jobs) == meta['recorded_jobs'] and set(jobs) <= set(groups)
    representative = {m: rep for rep, members in groups.items() for m in members}
    termination = PAPER.parent / meta['termination_snapshot'] / 'termination.tsv'
    term_meta = json.loads((termination.parent / 'metadata.json').read_text())
    assert hashlib.sha256(termination.read_bytes()).hexdigest() == term_meta['results_sha256']
    terminating = {r['symbol'] for r in read_tsv(termination) if r['verdict'] == 'YES'}
    rechecked = rechecked_originals(data)

    rows = []
    for d in definitions:
        job = jobs.get(representative[d['symbol']])
        rows.append(dict(symbol=d['symbol'], kind=d['kind'], ctrs_rules=d['ctrs_rules'],
                         representative=representative[d['symbol']],
                         verdict=original_verdict(job, rechecked),
                         recorded_verdict=job['verdict'] if job else '-',
                         normalized=job['normalized'] if job else '-',
                         termination_yes='yes' if d['symbol'] in terminating else 'no'))
    assert sum(r['verdict'] != 'Pending' for r in rows) == meta['recorded_definitions']

    report = {'cutoff': meta['cutoff'], 'recorded_jobs': meta['recorded_jobs'],
              'planned_jobs': meta['planned_jobs'],
              'recorded_definitions': meta['recorded_definitions'],
              'population': len(rows), 'kinds': {}}
    tex = ['% Generated by scripts/render_confluence_figures.py.',
           f"% Snapshot {meta['cutoff']} of {meta['run']}; no elapsed times are plotted."]
    for kind in KINDS:
        population = [r for r in rows if r['kind'] == kind]
        total = len(population)
        counts = collections.Counter(state(r['verdict']) for r in population)
        by_verdict = lambda v: sorted(int(r['ctrs_rules']) for r in population
                                      if r['verdict'] == v)
        report['kinds'][kind] = {
            'population': total,
            'counts': {s: counts[s] for s in STATES},
            'upgraded_by_retry': sorted(r['symbol'] for r in population
                                        if r['normalized'] != '-'),
            'yes_with_termination_yes': sum(r['verdict'] == 'YES' and r['termination_yes'] == 'yes'
                                            for r in population),
            'rule_range': {v: [xs[0], xs[-1]] for v in ('YES', 'MAYBE', 'TIMEOUT')
                           if (xs := by_verdict(v))},
            'maybe': sorted(r['symbol'] for r in population if r['verdict'] == 'MAYBE')}
        tex.append(rf'\def\crc{kind}total{{{total}}}')
        tex.append(rf'\def\crc{kind}yeslabel{{{counts["YES"]}/{total}'
                   rf' ({100*counts["YES"]/total:.1f}\%)}}')
        segments, start = [], 0
        for s in STATES:
            end = start + counts[s]
            if end > start:
                segments.append(rf'\crcsegment{{{start/total:.12f}}}'
                                rf'{{{end/total:.12f}}}{{{s}}}')
            start = end
        assert start == total
        tex.append(rf'\def\crc{kind}segments{{%' + '\n' + '\n'.join(segments) + '\n}')
    overall = collections.Counter(state(r['verdict']) for r in rows)
    keys = [rf'\verdictkey{{{s}}}{{{s}' + ('' if overall[s] else ' (0)') + '}'
            for s in STATES if overall[s] or s == 'NO']
    tex.append(r'\def\crclegend{%' + '\n' + r'\qquad'.join(keys) + '}')
    # The 2026-12-07 snapshot is the one the earlier draft reported: keep its
    # outcome counts locked; any other snapshot renders whatever it recorded.
    if meta['cutoff'] == PINNED_CUTOFF:
        assert report['kinds'] == PINNED_KINDS, report['kinds']
    write_tsv(data / 'definition-outcomes.tsv', list(rows[0]), rows)
    write_text(data / 'outcome-summary.json', json.dumps(report, indent=2) + '\n')
    write_text(data / 'outcome-data.tex', '\n'.join(tex) + '\n')
    print(f"CRC snapshot {meta['cutoff']}: {meta['recorded_jobs']}/{meta['planned_jobs']} slices, "
          f"{meta['recorded_definitions']}/{len(rows)} definitions; "
          f"original-slice YES {overall['YES']}, MAYBE {overall['MAYBE']}, "
          f"TIMEOUT {overall['TIMEOUT']}, inconclusive {overall['Inconclusive']}, "
          f"pending {overall['Pending']}")


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--data', type=Path, default=DEFAULT_DATA)
    main(parser.parse_args().data.resolve())
