"""Derive the reporting exclusions from a full `verify slice` Maude module.

Example (using the frozen matching-fix translator and specification):
  bin/spectec verify slice spec/*/*.spectec > whole.maude
  python3 derive_extern_exclusions.py whole.maude definitions.tsv > scope.json

Dependencies follow operator references in each equation's lhs, rhs and
conditions, as Rewrite_system.refs_of_rule does. Variable/sort annotations
are excluded. The empty static extern root is handled separately in reports.
"""
import argparse
import collections
import csv
import hashlib
import json
from pathlib import Path
import re

ROOTS = {
    'dynamic': ['ExternFunctionCall_eval', 'ExternMethodCall_eval'],
    'static': ['ExternFunctionCall_eval_lctk'],
}


def derive(module, definitions):
    operators = set(re.findall(r'^\s*op\s+(\S+)\s*:', module, re.M))
    reverse = collections.defaultdict(set)
    for line in module.splitlines():
        match = re.match(r'\s*c?eq\s+([^\s(]+)', line)
        if not match:
            continue
        for token in re.finditer(r'[$A-Za-z][-$A-Za-z0-9]*', line):
            if token[0] not in operators:
                continue
            if (line[token.end():token.end()+1] == ':'
                    or line[max(0, token.start()-1):token.start()] == ':'):
                continue
            reverse[token[0]].add(match[1])
    population = {d['symbol'] for d in definitions if int(d['ctrs_rules']) > 0}
    exclusions = {}
    for kind, roots in ROOTS.items():
        seen = {s.replace('_', '-') for s in roots}
        work = list(seen)
        while work:
            for caller in reverse[work.pop()] - seen:
                seen.add(caller)
                work.append(caller)
        exclusions[kind] = sorted(s for s in population if s.replace('_', '-') in seen)
    return {
        'reason': 'Extern evaluation translation is unsupported.',
        'roots': ROOTS,
        'module_sha256': hashlib.sha256(module.encode()).hexdigest(),
        'excluded_by_kind': exclusions,
        'excluded_extern_definitions': sorted(set().union(*map(set, exclusions.values()))),
    }


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('module', type=Path)
    parser.add_argument('definitions', type=Path)
    args = parser.parse_args()
    with args.definitions.open() as stream:
        definitions = list(csv.DictReader(stream, delimiter='\t'))
    print(json.dumps(derive(args.module.read_text(), definitions), indent=2))
