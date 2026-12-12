#!/usr/bin/env python3
"""Is every feed difference in feeddiff/ exactly the binding-condition rewrite?

Applies make_inputs.py's rewrite (`T1 = T2` with new variables in T2 -> `T2 := T1`,
Maude's left-to-right binding) to each recorded feed and compares the result with the
new translator's feed: equal bytes mean the translator change touched nothing else.
"""
import csv, hashlib, sys
from pathlib import Path
sys.path.insert(0, '/root/spectec-core/sweeps/mfe-warning-recheck-20261212-142944/code')
import make_inputs as mi  # noqa: E402

def rewrite(text):
    ctors = set()
    for line in text.splitlines():
        m = mi.OP.match(line)
        if m and m[2] and 'ctor' in m[2].split():
            ctors.add(m[1])
    out, problems, n = [], [], 0
    for line in text.split('\n'):
        m = mi.STATEMENT.match(line)
        if not m:
            out.append(line); continue
        indent, kind, body = m.groups()
        new, changes, issues = mi.fix_statement(kind, body, ctors)
        n += len(changes); problems += issues
        out.append(f'{indent}{kind} {new} .')
    return '\n'.join(out), n, problems

d = Path(sys.argv[1])
rows = list(csv.DictReader((d/'feeds.tsv').open(), delimiter='\t'))
same = differ = 0; bad = []; total = 0
for r in rows:
    old = Path(r['recorded_feed']).read_text()
    fixed, n, problems = rewrite(old)
    if r['changed'] == 'no':
        assert n == 0 and not problems, r['representative']
        continue
    new = (d/'feeds'/f"{int(r['job']):04d}.maude").read_text()
    total += n
    if fixed == new and not problems: same += 1
    else: differ += 1; bad.append((r['representative'], n, problems[:2]))
print(f'changed jobs: {same} equal to the rewrite of the recorded feed, {differ} not; {total} conditions rewritten')
for b in bad[:10]: print(b)
