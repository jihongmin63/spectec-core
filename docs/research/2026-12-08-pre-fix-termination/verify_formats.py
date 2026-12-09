#!/usr/bin/env python3
"""Compare all four emitted rule lists modulo bijective symbol/variable renaming."""
import datetime
import hashlib
import json
from pathlib import Path
import re
import xml.etree.ElementTree as ET
from replay_trs import parse_term

BASE = Path('/root/spectec-core/sweeps/termination-pre-fix-20261208')


def terms_tpdb(file):
    variables = set()
    for line in file.read_text().splitlines():
        if line.startswith('(VAR'):
            variables = set(line[4:].rstrip(')').split())
        elif ' -> ' in line:
            lhs, rhs = map(parse_term, line.strip().split(' -> '))
            yield lhs, rhs, variables


def terms_xml(file):
    def term(el):
        if el.tag == 'var':
            variables.add(el.text)
            return el.text, ()
        assert el.tag == 'funapp'
        return el.find('name').text, tuple(term(arg[0]) for arg in el.findall('arg'))
    for event, el in ET.iterparse(file, events=['end']):
        if el.tag != 'rule':
            continue
        variables = set()
        lhs, rhs = term(el.find('lhs')[0]), term(el.find('rhs')[0])
        yield lhs, rhs, variables
        el.clear()


def terms_ari(file):
    functions = set()
    for line in file.read_text().splitlines():
        if line.startswith('(fun '):
            functions.add(line.split()[1])
        elif line.startswith('(rule '):
            tokens = re.findall(r'[^\s()]+|[()]', line)
            variables = set()
            def term(i):
                if tokens[i] != '(':
                    name = tokens[i]
                    if name not in functions:
                        variables.add(name)
                    return (name, ()), i+1
                name = tokens[i+1]
                assert name in functions
                args = []
                i += 2
                while tokens[i] != ')':
                    arg, i = term(i)
                    args.append(arg)
                return (name, tuple(args)), i+1
            lhs, i = term(2)
            rhs, i = term(i)
            assert i == len(tokens)-1 and tokens[i] == ')'
            yield lhs, rhs, variables


def canonical_digest(rules):
    functions = {}
    arities = {}
    digest = hashlib.sha256()
    count = 0
    for lhs, rhs, variables in rules:
        renamed_vars = {}
        def canonical(t):
            name, args = t
            if name in variables:
                assert not args
                if name not in renamed_vars:
                    renamed_vars[name] = len(renamed_vars)
                return ('V', renamed_vars[name])
            key = (name, len(args))
            arities.setdefault(name, set()).add(len(args))
            if key not in functions:
                functions[key] = len(functions)
            return ('F', functions[key], tuple(canonical(arg) for arg in args))
        pair = canonical(lhs), canonical(rhs)
        digest.update(repr(pair).encode()+b'\n')
        count += 1
    return dict(rules=count, canonical_sha256=digest.hexdigest(), functions=len(functions),
                overloaded_names=sorted(k for k,v in arities.items() if len(v)>1))


def main():
    data = json.loads((BASE/'inputs.json').read_text())
    results = []
    for symbol, info in data.items():
        parsers = [('aprove', terms_tpdb), ('natt', terms_xml),
                   ('nattpp', terms_ari), ('muterm', terms_tpdb)]
        records = {tool: canonical_digest(parser(Path(info['files'][tool]['path'])))
                   for tool, parser in parsers}
        assert len({r['canonical_sha256'] for r in records.values()}) == 1, (symbol, records)
        assert all(r['rules'] == info['trs_rules'] for r in records.values())
        results.append(dict(symbol=symbol, formats=records))
    out = BASE/'format-equivalence.json'
    assert not out.exists()
    out.write_text(json.dumps(dict(checked_at_kst=datetime.datetime.now(
        datetime.timezone(datetime.timedelta(hours=9))).isoformat(),
        method='Ordered rule trees canonicalized by global (function,arity) bijection and rule-local variable bijection',
        result='all four rule lists equivalent modulo renaming', results=results), indent=2)+'\n')
    print('verified',len(results),'definitions x four formats')


if __name__ == '__main__':
    main()
