#!/usr/bin/env python3
"""Compare d3c94122 and 69145b19 analysis inputs per symbol.

Reads changeset/digests-<label>-<kind>.tsv (label, kind, index, symbol, rc,
sha256 of stdout), list-<label>.txt (verify slice --list-symbols: symbol,
slice rule count) and out/<label>/trs/<index>.err (TRS statistics line).
Writes changeset.tsv and changeset-summary.json, and the target lists
termination-symbols.txt (TRS changed) and confluence-symbols.txt (slice changed).
"""
import json
from pathlib import Path
import re
import sys

OLD, NEW = 'd3c94122', '69145b19'
here = Path(sys.argv[1]) if len(sys.argv) > 1 else Path('.')
symbols = (here/'symbols.txt').read_text().split('\n')[:-1]


def digests(label, kind):
    rows = {}
    for line in (here/f'digests-{label}-{kind}.tsv').read_text().splitlines():
        lab, k, index, symbol, rc, digest = line.split('\t')
        if (lab, k) != (label, kind) or symbols[int(index)] != symbol or symbol in rows:
            raise SystemExit(f'bad digest row: {line!r}')
        rows[symbol] = (int(rc), digest)
    if set(rows) != set(symbols):
        raise SystemExit(f'{label}/{kind}: {len(rows)} of {len(symbols)} symbols')
    return rows


def sizes(label):
    return dict(line.split('\t') for line in (here/f'list-{label}.txt').read_text().splitlines())


STATS = re.compile(r'^eqs=\d+ rules=\d+ u=\d+ vars=\d+ owise=\d+$')


def trs_stats(label, index):
    lines = [l for l in (here/f'out/{label}/trs/{index:04d}.err').read_text().splitlines() if STATS.match(l)]
    if len(lines) != 1:
        raise SystemExit(f'{label} trs {index}: {len(lines)} statistics lines')
    return lines[0]


d = {(label, kind): digests(label, kind) for label in (OLD, NEW) for kind in ('slice', 'trs')}
size = {label: sizes(label) for label in (OLD, NEW)}
bad_rc = [(label, kind, s) for (label, kind), rows in d.items() for s, (rc, _) in rows.items() if rc != 0]
if bad_rc:
    raise SystemExit(f'nonzero exit: {bad_rc[:5]}')

columns = ['symbol', 'kind', 'slice_rules_old', 'slice_rules_new', 'slice_rules_delta',
           'slice_sha256_old', 'slice_sha256_new', 'slice_changed',
           'trs_stats_old', 'trs_stats_new', 'trs_sha256_old', 'trs_sha256_new', 'trs_changed']
out = ['\t'.join(columns)]
slice_changed, trs_changed, size_changed = [], [], []
for i, s in enumerate(symbols):
    so, sn = d[(OLD, 'slice')][s][1], d[(NEW, 'slice')][s][1]
    to, tn = d[(OLD, 'trs')][s][1], d[(NEW, 'trs')][s][1]
    ro, rn = int(size[OLD][s]), int(size[NEW][s])
    if so != sn:
        slice_changed.append(s)
    if to != tn:
        trs_changed.append(s)
    if ro != rn:
        size_changed.append(s)
    out.append('\t'.join(map(str, [s, 'function' if s.startswith('$') else 'relation', ro, rn, rn-ro,
                                   so, sn, int(so != sn), trs_stats(OLD, i), trs_stats(NEW, i),
                                   to, tn, int(to != tn)])))
(here/'changeset.tsv').write_text('\n'.join(out)+'\n')
(here/'termination-symbols.txt').write_text(''.join(s+'\n' for s in trs_changed))
(here/'confluence-symbols.txt').write_text(''.join(s+'\n' for s in slice_changed))
deltas = sorted({int(size[NEW][s])-int(size[OLD][s]) for s in size_changed})
summary = dict(symbols=len(symbols), slice_changed=len(slice_changed), trs_changed=len(trs_changed),
               slice_rule_count_changed=len(size_changed), slice_rule_deltas=deltas,
               trs_set_equals_slice_set=set(trs_changed) == set(slice_changed),
               rule_count_set_equals_slice_set=set(size_changed) == set(slice_changed),
               kinds=dict(functions=sum(s.startswith('$') for s in slice_changed),
                          relations=sum(not s.startswith('$') for s in slice_changed)),
               old_binary=OLD, new_binary=NEW)
(here/'changeset-summary.json').write_text(json.dumps(summary, indent=2)+'\n')
print(json.dumps(summary, indent=2))
