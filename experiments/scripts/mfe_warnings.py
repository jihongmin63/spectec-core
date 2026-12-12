#!/usr/bin/env python3
"""Tabulate Maude's "variable ... is used before it is bound" warnings per CRC job.

Reads a confluence run's MFE output kept by capture_mfe.py (tools/mfe/jobs/<index>/attempt-*/
proofs/<pid>/stderr.log) and writes one row per job: representative, group size, verdict, the
number of such warnings in the attempt that produced the verdict, and the distinct warned
variables and statement heads. Maude does not execute a statement with such a variable; the
CRC still computes critical pairs with it (checked on a small module, where the warned form and
the matching-condition form `X := t` gave the same critical pairs and verdict). Maude wraps long
lines at spaces, so every space in the warning may be a line break. The run directory is only read.
"""
import argparse
import csv
import json
from pathlib import Path
import re

WARN = re.compile(r'variable\s+(\S+)\s+is\s+used\s+before\s+it\s+is\s+bound\s+in\s+(equation|rule|membership\s+axiom):'
                  r'\s+c?(eq|rl|mb)\s+(\S+?)\(')
COUNT = re.compile(r'is\s+used\s+before\s+it\s+is\s+bound')


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('run', type=Path)
    p.add_argument('out', type=Path)
    a = p.parse_args()
    config = json.loads((a.run/'config.json').read_text())
    groups = json.loads((a.run/'groups.json').read_text())
    rows = {r['symbol']: r for r in csv.DictReader((a.run/'results.tsv').open(), delimiter='\t')}
    out = []
    for index, rep in enumerate(config['symbols']):
        job = a.run/f'tools/mfe/jobs/{index:04d}'
        result = json.loads((job/'result.json').read_text())
        logs = sorted((a.run/result['attempt']/'proofs').glob('*/stderr.log'))
        text = ''.join(log.read_text(errors='replace') for log in logs)
        found = WARN.findall(text)
        count = len(COUNT.findall(text))
        out.append(dict(index=index, representative=rep, members=len(groups[rep]), verdict=rows[rep]['verdict'],
                        warnings=count, variables=','.join(sorted({f[0] for f in found})),
                        statements=','.join(sorted({f[3] for f in found}))))
    with a.out.open('w', newline='') as stream:
        writer = csv.DictWriter(stream, fieldnames=list(out[0]), delimiter='\t', lineterminator='\n')
        writer.writeheader()
        writer.writerows(out)
    warned = [r for r in out if r['warnings']]
    print(f'{a.out}: {len(out)} jobs, {len(warned)} with warnings')


if __name__ == '__main__':
    main()
