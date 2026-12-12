#!/usr/bin/env python3
"""Classify the critical pairs CRC left unjoined in each MAYBE job of a snapshot.

Reads, for every MAYBE job in SNAPSHOT/jobs.tsv, the MFE output the run kept
(tools/mfe/jobs/<index>/<attempt>/proofs/*/stdout.log) and writes
SNAPSHOT/maybe-pairs.tsv (one row per pending pair) and maybe-pairs.txt (the
pairs as CRC printed them). The run directory is only read.

A pair is a determinacy pair when its two sides are equal once CRC's renamed
copies (#x#) are identified with the originals: every renamed variable is bound
by a condition over the same subject as its original, so the pair is joinable
whenever that subject has a unique normal form. Its class is decided here. The
other pairs were read by hand; MANUAL records the reading, and the script fails
if a job's pairs do not match it.
"""
import argparse
import csv
import json
from pathlib import Path
import re

MANUAL = {
    # job: [(class, note)] for its non-determinacy pairs, in CRC's order.
    # Read from the MAYBE jobs of sweeps/confluence-direct-30m-20261210-155810
    # (289174eb, conditions printed as `s = t`); a run on other MFE input needs
    # its own reading.
    '$lvalue_as_expression': [
        ('infeasible', 'match-sliceop-colon-0 and match-sliceop-plus-colon-0 on one sliceop')] * 2,
    '$expression_as_lvalue': [
        ('infeasible', 'match-sliceop-colon-0 and match-sliceop-plus-colon-0 on one sliceop')] * 2,
    '$find_action': [
        ('infeasible', 'head name equal to the key and eq-prefixedNameIR(key, key) = false')] * 2,
    '$find_action_prime': [
        ('infeasible', 'head name equal to the key and eq-prefixedNameIR(key, key) = false')] * 2,
    '$find_name_annotation_opt': [
        ('infeasible', 'one call equal to some(...) and to none')] * 2,
    '$partition_parameterListIR': [
        ('overlap', 'name in both the default and the optional list'),
        ('infeasible', 'name in neither list and in the optional list'),
        ('overlap', 'name in both the default and the optional list'),
        ('infeasible', 'name in neither list and in the default list'),
        ('infeasible', 'name in neither list and in the optional list'),
        ('infeasible', 'name in neither list and in the default list')],
}
PENDING = re.compile(r'The following critical pairs must be proved joinable:(.*?)(?=The module is|The following proof obligations|MFE>)', re.S)
PAIR = re.compile(r'^\s*(c?cp) (\S+)\s*$', re.M)


def squash(text):
    return re.sub(r'\s+', '', text)


def pairs(stdout):
    block = PENDING.search(stdout).group(1)
    heads = list(PAIR.finditer(block))
    for i, head in enumerate(heads):
        body = block[head.end():heads[i + 1].start() if i + 1 < len(heads) else len(block)]
        yield head[1], head[2], body.strip()


def determinacy(body):
    flat = ' '.join(body.split())
    match = re.match(r'(.*?) = (.*?)(?: if (.*))?\.$', flat)
    left, right = match[1], match[2]
    unrename = lambda s: squash(re.sub(r'#([^#\s]+)#', r'\1', s))
    return unrename(left) == unrename(right) and left != right


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('snapshot', type=Path)
    args = parser.parse_args()
    meta = json.loads((args.snapshot/'metadata.json').read_text())
    run = Path(__file__).resolve().parents[2]/meta['run']
    config = json.loads((args.snapshot/'config.json').read_text())
    index = {s: i for i, s in enumerate(config['symbols'])}
    jobs = list(csv.DictReader((args.snapshot/'jobs.tsv').open(), delimiter='\t'))
    rows, text = [], []
    for job in jobs:
        if job['verdict'] != 'MAYBE':
            continue
        rep = job['representative']
        result = json.loads((run/f'tools/mfe/jobs/{index[rep]:04d}/result.json').read_text())
        logs = sorted((run/result['attempt']/'proofs').glob('*/stdout.log'))
        assert len(logs) == 1, rep
        manual = list(MANUAL.get(rep, []))
        for kind, name, body in pairs(logs[0].read_text(errors='replace')):
            if determinacy(body):
                klass, note = 'determinacy', 'sides equal up to condition-bound renaming'
            else:
                klass, note = manual.pop(0)
            rows.append(dict(representative=rep, members=job['members'], pair=name, kind=kind,
                             pair_class=klass, note=note))
            text.append(f'== {rep} {kind} {name} [{klass}]\n{body}\n')
        assert not manual, (rep, 'manual reading lists more pairs than CRC left')
    with (args.snapshot/'maybe-pairs.tsv').open('w', newline='') as stream:
        writer = csv.DictWriter(stream, fieldnames=list(rows[0]), delimiter='\t', lineterminator='\n')
        writer.writeheader()
        writer.writerows(rows)
    (args.snapshot/'maybe-pairs.txt').write_text('\n'.join(text))
    by_job = {}
    for r in rows:
        by_job.setdefault(r['representative'], set()).add(r['pair_class'])
    summary = {k: sum(r['pair_class'] == k for r in rows) for k in ('determinacy', 'infeasible', 'overlap')}
    print(f'{len(by_job)} MAYBE jobs, {len(rows)} pending pairs: {summary}')
    for label, test in [('determinacy only', lambda s: s == {'determinacy'}),
                        ('infeasible, no overlap', lambda s: 'infeasible' in s and 'overlap' not in s),
                        ('overlap', lambda s: 'overlap' in s)]:
        names = sorted(j for j, s in by_job.items() if test(s))
        members = sum(int(next(r['members'] for r in rows if r['representative'] == j)) for j in names)
        print(f'  {label}: {len(names)} jobs, {members} definitions')


if __name__ == '__main__':
    main()
