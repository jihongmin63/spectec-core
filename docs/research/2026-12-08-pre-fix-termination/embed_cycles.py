#!/usr/bin/env python3
"""Replay known ground cycles inside each frozen whole-slice TRS containing the head.

This proves a property of the entire exported TRS, not reachability from each
slice's designated source entry. No solver results are inferred or overwritten.
"""
import datetime
import hashlib
import json
from pathlib import Path
import re
import replay_trs as tr

BASE = Path('/root/spectec-core/sweeps/termination-pre-fix-20261208')


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def read(file):
    text = file.read_text()
    variables = set(re.search(r'^\(VAR (.*)\)$', text, re.M)[1].split())
    return variables, [line.strip() for line in text.splitlines() if ' -> ' in line]


def canonical(rule, variables):
    renamed = {}
    def token(m):
        name = m[0]
        if name not in variables:
            return name
        if name not in renamed:
            renamed[name] = f'VAR{len(renamed)}'
        return renamed[name]
    return re.sub(r'[^\s(),]+', token, rule)


def helper_shift(text, offset):
    return re.sub(r'\bu_(\d+)\b', lambda m: 'u_'+str(int(m[1])+offset), text)


def main():
    inputs = json.loads((BASE/'inputs.json').read_text())
    templates = {}
    for head in ('bitstr_to_int', 'strip_prefix_rec', 'strip_suffix_rec'):
        file = BASE/f'witnesses/{head}-before-trs-replay.json'
        evidence = json.loads(file.read_text())
        variables, rules = read(Path(evidence['input']))
        templates[head] = (file, evidence, variables, rules)
    results = []
    for symbol, meta in inputs.items():
        file = Path(meta['files']['aprove']['path'])
        text = file.read_text()
        present = [h for h in templates if '\n  d_'+h+'(' in text]
        if not present:
            continue
        assert sha(file) == meta['files']['aprove']['sha256']
        variables, rules = read(file)
        lookup = {canonical(rule, variables): (i, rule) for i, rule in enumerate(rules, 1)}
        for head in present:
            template_file, evidence, oldvars, oldrules = templates[head]
            first = 'd_'+head+'('
            old_first = next(rule for rule in oldrules if rule.startswith(first))
            new_first = next(rule for rule in rules if rule.startswith(first))
            old_helper = int(re.search(r'-> u_(\d+)\(', old_first)[1])
            new_helper = int(re.search(r'-> u_(\d+)\(', new_first)[1])
            offset = new_helper-old_helper
            current = tr.parse_term(helper_shift(evidence['start'], offset))
            start = current
            mapped = []
            for step in evidence['path']:
                old_rule = oldrules[step['rule']-1]
                key = canonical(helper_shift(old_rule, offset), oldvars)
                index, rule = lookup[key]
                lhs, rhs = map(tr.parse_term, rule.split(' -> '))
                bindings = {}
                assert tr.match(lhs, tr.at(current, step['position']), variables, bindings)
                nxt = tr.replace(current, step['position'], tr.substitute(rhs, variables, bindings))
                assert tr.show(current) == helper_shift(step['before'], offset)
                assert tr.show(nxt) == helper_shift(step['after'], offset)
                current = nxt
                mapped.append(index)
            assert mapped and current == start
            results.append(dict(symbol=symbol, head=head, input=str(file), input_sha256=sha(file),
                template=str(template_file), template_sha256=sha(template_file), helper_offset=offset,
                mapped_rule_numbers=mapped, steps=len(mapped), result='verified_nonempty_ground_cycle'))
    out = BASE/'witnesses/full-input-cycle-embeddings.json'
    assert not out.exists()
    report = dict(verified_at_kst=datetime.datetime.now(datetime.timezone(datetime.timedelta(hours=9))).isoformat(),
        scope='Whole exported TRS, not source reachability from every root; separate from all six solver verdicts.',
        results=results)
    out.write_text(json.dumps(report, indent=2)+'\n')
    print(json.dumps({h: sum(x['head']==h for x in results) for h in templates}))


if __name__ == '__main__':
    main()
