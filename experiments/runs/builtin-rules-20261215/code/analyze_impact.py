#!/usr/bin/env python3
"""Reconcile changed inputs, source aliases and the full CRC partition."""
import csv
import json
from pathlib import Path

ROOT = Path(__file__).resolve().parents[3]
BASE = ROOT / 'sweeps/builtin-rules-20261215'
POST = BASE / 'postpatch'
TARGETS = ['sum_int', 'max_int', 'min_int', 'text_to_int', 'split_text', 'sort_',
           'bits_to_int_unsigned', 'bits_to_int_signed', 'int_to_bits_unsigned',
           'int_to_bits_signed', 'bitacc_replace', 'init_objectState', 'init_archState',
           'eval_extern_function_call', 'eval_extern_method_call']

def read(path):
    return json.loads(path.read_text())

def tsv(path):
    with path.open() as f:
        return list(csv.DictReader(f, delimiter='\t'))

def write_tsv(path, rows, fields):
    with path.open('w') as f:
        writer = csv.DictWriter(f, fieldnames=fields, delimiter='\t', lineterminator='\n')
        writer.writeheader(); writer.writerows(rows)

def main():
    before_rows, after_rows = (read(BASE / p / 'feeds.json') for p in ['prepatch', 'postpatch'])
    before, after = ({r['symbol']: r for r in rows} for rows in [before_rows, after_rows])
    assert len(before_rows) == len(before) == len(after_rows) == len(after) == 868
    assert set(before) == set(after)
    old, new = (read(BASE / p / 'groups.json') for p in ['prepatch', 'postpatch'])
    def partition(groups, feeds):
        seen = {}
        for rep, members in groups.items():
            assert members and members[0] == rep and len(set(members)) == len(members)
            for s in members:
                assert s not in seen
                assert feeds[s]['slice_sha256'] == feeds[rep]['slice_sha256']
                seen[s] = rep
        assert set(seen) == set(feeds)
        assert len({feeds[rep]['slice_sha256'] for rep in groups}) == len(groups)
        return seen
    old_rep, new_rep = partition(old, before), partition(new, after)
    original = tsv(ROOT / 'paper/evidence/2026-12-15-builtin-completeness-impact/analysis15-affected-definitions.tsv')
    candidates = {r['measurement_symbol']: r for r in original}
    assert len(original) == len(candidates) == 47
    origins = {r['symbol']: r for r in tsv(POST / 'symbol-origins.tsv')}
    aliases = {r['head'] for r in tsv(POST / 'alias-forwarders.tsv')}
    definitions = {r['symbol']: r for r in tsv(ROOT / 'paper/data/evaluation-2026-12-15/termination/definitions.tsv')}
    changes = []
    dependents = {name: [] for name in TARGETS}
    for symbol, row in after.items():
        refs = set((POST / 'slices' / f"{int(row['index']):04d}.references").read_text().splitlines())
        reached = [name for name in TARGETS if '$' + name in refs]
        for name in reached:
            dependents[name].append(symbol)
        changed = [k for k in ['slice_sha256', 'trs_sha256'] if row[k] != before[symbol][k]]
        source = origins.get(symbol, {}).get('source_name', symbol)
        if symbol in candidates:
            assert candidates[symbol]['source_symbol'] == source, (symbol, source)
        if changed:
            changes.append(dict(symbol=symbol, source_name=source, kind=definitions[symbol]['kind'],
                original_candidate=symbol in candidates, changed_inputs=','.join(changed),
                old_representative=old_rep[symbol], new_representative=new_rep[symbol],
                before_rules=before[symbol]['rules'], after_rules=row['rules'],
                reachable_added_builtins=','.join(reached),
                reachable_alias_forwarders=','.join(sorted(refs & aliases))))
    changed_symbols = {r['symbol'] for r in changes}
    intersections = [dict(old_representative=o, new_representative=n,
        members=sorted(set(om) & set(nm))) for o, om in old.items() for n, nm in new.items()
        if set(om).intersection(nm)]
    splits = {o: sorted({new_rep[s] for s in members}) for o, members in old.items()
              if len({new_rep[s] for s in members}) > 1}
    merges = {n: sorted({old_rep[s] for s in members}) for n, members in new.items()
              if len({old_rep[s] for s in members}) > 1}
    summary = dict(definitions=868, old_groups=len(old), new_groups=len(new),
        original_candidates=47, changed_definitions=len(changes),
        changed_outside_candidates=sorted(changed_symbols - candidates.keys()),
        unchanged_candidates=sorted(candidates.keys() - changed_symbols),
        planned_termination_pairs=6 * len(changes),
        affected_new_groups=[rep for rep, members in new.items() if changed_symbols.intersection(members)],
        group_splits=splits, group_merges=merges,
        builtin_dependency_counts={name: len(xs) for name, xs in dependents.items()})
    fields = ['symbol', 'source_name', 'kind', 'original_candidate', 'changed_inputs',
              'old_representative', 'new_representative', 'before_rules', 'after_rules', 'reachable_added_builtins',
              'reachable_alias_forwarders']
    write_tsv(POST / 'affected-definitions.tsv', changes, fields)
    for name, data in [('impact-summary.json', summary), ('group-intersections.json', intersections),
                       ('builtin-dependents.json', dependents)]:
        (POST / name).write_text(json.dumps(data, indent=2) + '\n')
    print(json.dumps(summary, indent=2))

if __name__ == '__main__':
    main()
