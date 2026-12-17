#!/usr/bin/env python3
"""Merge selective source reviews without modifying historical audit records."""
import collections
import csv
import json
import reconcile as r


def count(rows, key):
    return dict(collections.Counter(row[key] for row in rows))


def write_table(name, rows):
    keys = ['definition', 'kind', 'tool_result', 'verdict', 'previous_tool_result',
            'previous_verdict', 'disposition', 'incremental_evidence']
    with (r.OUT / name).open('w') as stream:
        writer = csv.DictWriter(stream, keys, delimiter='\t', extrasaction='ignore')
        writer.writeheader()
        writer.writerows(rows)


def main():
    r.main()
    decisions = {(row['property'], row['definition']): row
                 for row in r.read(r.OUT / 'decisions.json')}
    _, latest_term, latest_crc = r.selected(r.NEW)
    prior_term = r.index(r.tsv(r.TERM / 'results.tsv'), '정의')
    prior_crc = r.index(r.read(r.CRC / 'combined-results.json'), 'definition')
    term_review = r.index(r.read(r.OUT / 'termination/results.json')['results'], 'definition')
    crc_review = r.index(r.read(r.OUT / 'confluence/results.json')['results'], 'definition')
    select = r.read(r.OUT / 'select-action/result.json')
    assert select['definition'] == '$select_action'
    crc_review[select['definition']] = select
    fresh = r.read(r.OUT / 'fresh-typeids/result.json')
    assert fresh['definition'] == '$fresh_typeIds'
    crc_review[fresh['definition']] = fresh
    expected = lambda prop: {s for (p, s), row in decisions.items()
                             if p == prop and row['disposition'] != 'reuse-unchanged'}
    assert set(term_review) == expected('termination')
    assert set(crc_review) == expected('confluence')
    merged = {}
    for prop, latest, previous, reviews, source in [
        ('termination', latest_term, prior_term, term_review, r.TERM / 'results.tsv'),
        ('confluence', latest_crc, prior_crc, crc_review, r.CRC / 'combined-results.json')]:
        rows = []
        for symbol in sorted(latest):
            old = previous[symbol]
            d = decisions[prop, symbol]
            old_verdict = old['검토 판정'] if prop == 'termination' else old['verdict']
            old_tool = old['도구 최선 결과'] if prop == 'termination' else old['tool_result']
            verdict = reviews[symbol]['verdict'] if symbol in reviews else old_verdict
            assert verdict in {'TRUE', 'FALSE', 'UNKNOWN'}
            evidence = (('select-action/evidence.md' if symbol == '$select_action' and prop == 'confluence'
                         else 'fresh-typeids/evidence.md' if symbol == '$fresh_typeIds' and prop == 'confluence'
                         else f'{prop}/evidence.md') if symbol in reviews else '')
            rows.append(dict(definition=symbol, kind=d['kind'],
                tool_result=d['latest_tool_result'], verdict=verdict,
                previous_tool_result=old_tool, previous_verdict=old_verdict,
                disposition=d['disposition'], incremental_evidence=evidence,
                prior_evidence=dict(path=str(source.relative_to(r.ROOT)),
                                    sha256=r.sha(source), definition=symbol),
                prior_reason=old.get('근거', old.get('reason')),
                semantic_scope='current_source_ground_call',
                input_scope='finite_ground_declared_typed_values',
                **({'representative': latest[symbol]['representative'],
                    'global_ctrs_verdict': 'UNKNOWN'} if prop == 'confluence' else {})))
        merged[prop] = rows
        r.dump(prop + '-results.json', rows)
        write_table(prop + '-results.tsv', rows)
    summary = dict(snapshot=str(r.NEW.relative_to(r.ROOT)),
                   scope=r.read(r.OUT / 'reconciliation.json')['scope'],
                   new_checker_runs=0, unchanged_counterexample_reruns=0)
    for prop, rows in merged.items():
        summary[prop] = dict(definitions=len(rows), counts=count(rows, 'verdict'),
            by_tool={tool: count([v for v in rows if v['tool_result'] == tool], 'verdict')
                     for tool in ['YES', 'MAYBE']},
            by_kind={kind: count([v for v in rows if v['kind'] == kind], 'verdict')
                     for kind in ['function', 'relation']},
            dispositions=count(rows, 'disposition'),
            changed_source_judgments=[dict(definition=v['definition'],
                old=v['previous_verdict'], new=v['verdict'], evidence=v['incremental_evidence'])
                for v in rows if v['previous_verdict'] != v['verdict']],
            unresolved=[v['definition'] for v in rows if v['verdict'] == 'UNKNOWN'])
    r.dump('summary.json', summary)
    print(json.dumps(summary, indent=2))


if __name__ == '__main__':
    main()
