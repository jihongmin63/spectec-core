#!/usr/bin/env python3
"""Cross-check elaborated P4 builtin declarations against effective registry."""
import json
import re
from collections import Counter
from pathlib import Path

ROOT = Path('/root/spectec-core')
OUT = ROOT / 'paper/evidence/2026-12-15-builtin-completeness-impact/interpreter'
lines = (OUT / 'logs/inventory.tsv').read_text().splitlines()
decls = []
reg_names = []
has = {}
for line in lines:
    fields = line.split('\t')
    if fields[0] == 'DECL':
        decls.append(dict(name=fields[1], type_arity=int(fields[2]), value_arity=int(fields[3]), source=fields[4]))
    elif fields[0] == 'REG':
        reg_names.append(fields[1])
    elif fields[0] == 'HAS':
        has[fields[1]] = fields[2] == 'true'

files = [ROOT / 'spectec/targets/p4/builtins' / (n + '.ml') for n in
         ('nats', 'ints', 'texts', 'lists', 'sets', 'maps', 'numerics', 'fresh', 'ebpf')]
pattern = re.compile(r'\(\s*"(?P<name>\w+)"\s*,\s*'
                     r'(?:Define\.make_with_callback\s*~args:\s*\(?\s*)?'
                     r'Define\.T(?P<t>\d+)\.a(?P<a>\d+)', re.S)
registrations = []
for path in files:
    body = path.read_text()
    for match in pattern.finditer(body):
        registrations.append(dict(name=match['name'], type_arity=int(match['t']),
                                  value_arity=int(match['a']),
                                  source=str(path.relative_to(ROOT)) + ':' +
                                  str(body.count('\n', 0, match.start('name')) + 1)))

by_reg = {r['name']: r for r in registrations}
by_decl = {d['name']: d for d in decls}
missing = [d for d in decls if d['name'] not in reg_names]
extra = [r for r in registrations if r['name'] not in by_decl]
mismatch = [dict(declaration=d, registration=by_reg[d['name']]) for d in decls
            if d['name'] in by_reg and
            (d['type_arity'], d['value_arity']) !=
            (by_reg[d['name']]['type_arity'], by_reg[d['name']]['value_arity'])]
duplicate_declarations = [n for n, c in Counter(d['name'] for d in decls).items() if c > 1]
duplicate_registrations = [n for n, c in Counter(reg_names).items() if c > 1]
assert len(decls) == 50 and len(reg_names) == 44 and len(registrations) == 44
assert Counter(r['name'] for r in registrations) == Counter(reg_names)
assert all(has[d['name']] == (d['name'] in reg_names) for d in decls)
result = dict(counts=dict(declarations=len(decls), registrations=len(reg_names),
                          matched=len(decls)-len(missing), missing=len(missing),
                          extra=len(extra), arity_mismatch=len(mismatch),
                          duplicate_declarations=len(duplicate_declarations),
                          duplicate_registrations=len(duplicate_registrations)),
              declarations=decls, registrations=registrations,
              missing=missing, extra=extra, arity_mismatch=mismatch,
              duplicate_declarations=duplicate_declarations,
              duplicate_registrations=duplicate_registrations,
              runtime_membership=has)
(OUT / 'inventory.json').write_text(json.dumps(result, indent=2) + '\n')
print(json.dumps(result['counts'], sort_keys=True))
print('missing:', ', '.join(d['name'] for d in missing))
