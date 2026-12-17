#!/usr/bin/env python3
"""Reconcile the latest measured population with the archived source audits.

This checks identity and selection, not the source properties themselves.
It never runs a checker or modifies an archived result.
"""
import collections
import csv
import hashlib
import json
from pathlib import Path

ROOT = Path(__file__).resolve().parents[3]
OUT = Path(__file__).resolve().parent
OLD = ROOT / 'paper/data/evaluation-2026-12-15'
NEW = ROOT / 'paper/data/evaluation-2026-12-15-builtin-rules'
TERM = ROOT / 'paper/evidence/2026-12-14-source-termination-audit'
CRC = ROOT / 'paper/evidence/2026-12-15-confluence-unknown-reanalysis'
RUN = ROOT / 'sweeps/builtin-rules-20261215'


def read(path):
    return json.loads(path.read_text())


def tsv(path):
    with path.open() as stream:
        return list(csv.DictReader(stream, delimiter='\t'))


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def dump(name, obj):
    (OUT / name).write_text(json.dumps(obj, indent=2, ensure_ascii=False) + '\n')


def index(rows, key):
    result = {r[key]: r for r in rows}
    assert len(result) == len(rows), key
    return result


def selected(base):
    scope = index(tsv(base / 'confluence/definitions.tsv'), 'symbol')
    results = collections.defaultdict(set)
    term_rows = tsv(base / 'termination/termination.tsv')
    assert len({(r['symbol'], r['tool']) for r in term_rows}) == len(term_rows)
    for row in term_rows:
        if row['symbol'] in scope:
            results[row['symbol']].add(row['verdict'])
    term = {s: 'YES' if 'YES' in v else 'MAYBE'
            for s, v in results.items() if v & {'YES', 'MAYBE'}}
    groups = read(base / 'confluence/groups.json')
    crc = {}
    for row in tsv(base / 'confluence/confluence.tsv'):
        for symbol in groups[row['symbol']]:
            assert symbol not in crc
            crc[symbol] = {'tool_result': row['verdict'],
                           'representative': row['symbol']}
    assert set(crc) == set(scope)
    return scope, term, {s: r for s, r in crc.items()
                         if r['tool_result'] in {'YES', 'MAYBE'}}


def main():
    provenance = {}
    inputs = [TERM / 'results.tsv', TERM / 'source-map.json',
              CRC / 'combined-results.json', CRC / 'source-hashes.json',
              CRC / 'implementation-hashes.json', CRC / 'dependency-graph.json',
              RUN / 'postpatch/affected-definitions.tsv',
              RUN / 'postpatch/builtin-dependents.json',
              OUT / 'fresh-typeids/result.json']
    for base in [OLD, NEW]:
        inputs += [base / 'termination/termination.tsv',
                   base / 'confluence/confluence.tsv',
                   base / 'confluence/definitions.tsv',
                   base / 'confluence/groups.json']
    for path in inputs:
        provenance[str(path.relative_to(ROOT))] = sha(path)
    source_hashes = read(CRC / 'source-hashes.json')
    for row in source_hashes:
        assert sha(ROOT / row['path']) == row['sha256'], row['path']
        relative = Path(row['path']).relative_to('spectec/specs/p4')
        assert sha(RUN / 'postpatch/spec' / relative) == row['sha256']
    implementation_hashes = read(CRC / 'implementation-hashes.json')
    changed_implementations = [dict(row, current_sha256=sha(ROOT / row['path']))
                              for row in implementation_hashes
                              if sha(ROOT / row['path']) != row['sha256']]
    frozen_manifest = read(RUN / 'postpatch/manifest.json')
    for row in frozen_manifest['files']:
        assert sha(ROOT / row['path']) == row['sha256'], row['path']
    production = read(RUN / 'postpatch/implementation-verification.json')['production_sources']
    for row in production:
        assert sha(ROOT / row['path']) == row['sha256'], row['path']
        assert sha(RUN / 'postpatch/source' / row['path']) == row['sha256']
    for name, record in read(NEW / 'inputs/sources.json').items():
        assert sha(NEW / 'inputs' / name) == record['sha256'], name
        assert sha(ROOT / record['path']) == record['sha256'], record['path']
    for mode in ['termination', 'confluence']:
        assert read(NEW / 'inputs' / f'{mode}-progress.json')['state'] == 'complete'
        manifest = read(NEW / 'inputs' / f'{mode}-manifest.json')
        for row in manifest['files'] + manifest['external_tools']:
            assert sha(ROOT / row['path']) == row['sha256'], row['path']

    before = index(read(NEW / 'inputs/baseline-feeds.json'), 'symbol')
    after = index(read(NEW / 'inputs/updated-feeds.json'), 'symbol')
    assert set(before) == set(after)
    affected = {s for s in after if any(before[s][k] != after[s][k]
                for k in ['slice_sha256', 'trs_sha256'])}
    assert affected == set(index(tsv(RUN / 'postpatch/affected-definitions.tsv'), 'symbol'))
    scope, old_term, old_crc = selected(OLD)
    new_scope, new_term, new_crc = selected(NEW)
    assert set(scope) == set(new_scope) == set(after)
    prior_term = index(tsv(TERM / 'results.tsv'), '정의')
    prior_crc = index(read(CRC / 'combined-results.json'), 'definition')
    assert set(prior_term) == set(old_term)
    assert set(prior_crc) == set(old_crc)
    assert all(r['도구 최선 결과'] == old_term[s] for s, r in prior_term.items())
    assert all(r['tool_result'] == old_crc[s]['tool_result'] for s, r in prior_crc.items())

    registered = ['sum_int', 'min_int', 'split_text', 'sort_',
                  'int_to_bits_unsigned', 'int_to_bits_signed']
    dependents = read(RUN / 'postpatch/builtin-dependents.json')
    source_changes = collections.defaultdict(list)
    for builtin in registered:
        for symbol in dependents[builtin]:
            source_changes[symbol].append(builtin)
    assert set(source_changes) <= affected
    graph = read(CRC / 'dependency-graph.json')['nodes']
    def closure(root):
        todo, seen = [root], set()
        while todo:
            symbol = todo.pop()
            if symbol in seen:
                continue
            seen.add(symbol)
            todo.extend(graph.get(symbol, {}).get('calls', []))
        return sorted(s[1:] for s in seen if s in {'$' + b for b in registered})
    explicit = {r['symbol']: closure(r['source_symbol'])
                for r in read(TERM / 'source-map.json')
                if closure(r['source_symbol'])}
    assert {s: sorted(v) for s, v in source_changes.items()} == explicit
    def delta(old, new):
        return {'added': sorted(set(new) - set(old)),
                'removed': sorted(set(old) - set(new)),
                'changed': [{'definition': s, 'old': old[s], 'new': new[s]}
                            for s in sorted(set(new) & set(old)) if old[s] != new[s]],
                'counts': dict(collections.Counter(new.values()))}
    term_delta = delta(old_term, new_term)
    crc_delta = delta({s: r['tool_result'] for s, r in old_crc.items()},
                      {s: r['tool_result'] for s, r in new_crc.items()})
    decision_rows = []
    for prop, selected_rows, old_rows in [('termination', new_term, prior_term),
                                          ('confluence', new_crc, prior_crc)]:
        for symbol in sorted(selected_rows):
            prior = old_rows.get(symbol)
            if prior is None:
                disposition = 'new-audit-required'
            elif prop == 'confluence' and symbol == '$fresh_typeIds':
                disposition = 'unresolved-source-reanalysis'
            elif symbol in source_changes:
                disposition = 'source-contract-reanalysis'
            elif symbol in affected:
                disposition = 'preservation-impact-check'
            else:
                disposition = 'reuse-unchanged'
            decision_rows.append({'property': prop, 'definition': symbol,
                'kind': new_scope[symbol]['kind'], 'disposition': disposition,
                'prior_source_verdict': (prior['검토 판정'] if prop == 'termination'
                                         else prior['verdict']) if prior else None,
                'latest_tool_result': (selected_rows[symbol] if prop == 'termination'
                                       else selected_rows[symbol]['tool_result']),
                'changed_source_builtins': source_changes.get(symbol, [])})
    summary = {
        'snapshot': str(NEW.relative_to(ROOT)),
        'scope': 'Original finite ground declared-type source-call audit, including premises, helpers and partial inputs; no alpha-equivalence or accepted-P4 restriction. Fresh operational determinism and the explicitly unrestricted stateful RHS counterexample are supplementary properties, not replacements for its unresolved original table contract. Global CTRS confluence is separate.',
        'evaluated_definitions': len(scope), 'source_files_identical': len(source_hashes),
        'production_files_match_frozen_measurement': len(production),
        'changed_implementations': changed_implementations,
        'changed_generated_inputs': len(affected),
        'newly_registered_builtin_dependents': dict(source_changes),
        'dependency_check_limit': 'Frozen generated reachability and explicit source closure agree; manual semantic review covers changed existing builtins and opaque observers. Reachability alone is not a source proof.',
        'termination': dict(term_delta, selected=len(new_term),
                            affected_selected=len(affected & set(new_term))),
        'confluence': dict(crc_delta, selected=len(new_crc),
                           groups=len({r['representative'] for r in new_crc.values()}),
                           affected_selected=len(affected & set(new_crc))),
        'decisions': {prop: dict(collections.Counter(r['disposition'] for r in decision_rows
                                                    if r['property'] == prop))
                      for prop in ['termination', 'confluence']},
        'input_hashes': provenance,
    }
    dump('reconciliation.json', summary)
    dump('decisions.json', decision_rows)
    print(json.dumps({k: summary[k] for k in ['source_files_identical',
                      'production_files_match_frozen_measurement', 'termination',
                      'confluence', 'decisions']}, indent=2))


if __name__ == '__main__':
    main()
