#!/usr/bin/env python3
"""Measure one confluence job of a termination_full.py run: one distinct slice.

termination_full.py names a job by one symbol (``--symbol REP``) and gives it
its own ``--out``/``--proof-dir``.  Here REP stands for every symbol whose
analysis slice is identical (``groups.json``), and ``spectec verify confluence``
is asked about all of them at once: it checks the slice a single time and
records the others as copies (``=REP`` rows).  By default each slice is checked
once, as translated (direct CRC); ``--normalize`` passes the CLI's opt-in
normalization retries through.  Its rows are kept as ``confluence.tsv`` beside the one
row the driver reads, which uses the driver's six-column per-job schema (named
by its ``# spectec-termination-v1`` header):

    REP  mfe  <CRC verdict>  normalized=<strategy|-> chc=<ChC verdict> members=<n>  <seconds>  <error>
"""
import argparse
import json
import os
from pathlib import Path
import re
import subprocess
import sys

TOOL = 'mfe'
VERDICT = re.compile(r'(YES|NO|MAYBE|TIMEOUT)(?: \(normalized:([\w-]+)\))?$')


def parse_verdict(text):
    """(verdict, normalization strategy or None, error message)."""
    if text.startswith('ERROR: '):
        return 'ERROR', None, ' '.join(text[len('ERROR: '):].split()) or 'ERROR'
    match = VERDICT.fullmatch(text)
    if not match:
        raise ValueError(f'Unrecognized MFE verdict: {text!r}')
    return match[1], match[2], ''


def job_row(lines, rep, members):
    """The driver's row for REP's group, after checking the CLI asked the MFE
    exactly once: REP measured, every other member a copy of it."""
    rows = {}
    for line in lines:
        fields = line.split('\t')
        if len(fields) not in (4, 5) or fields[0] in rows:
            raise ValueError(f'Malformed or duplicate CLI row: {line!r}')
        rows[fields[0]] = fields
    if set(rows) != set(members):
        raise ValueError(f'CLI rows {sorted(rows)} do not match the group {sorted(members)}')
    copies = [s for s in members if s != rep]
    if len(rows[rep]) != 4 or any(rows[s][4:] != ['='+rep] for s in copies):
        raise ValueError('The CLI did not treat the group as one slice')
    _, crc, chc, seconds = rows[rep]
    verdict, strategy, error = parse_verdict(crc)
    coherence = parse_verdict(chc)[0]
    stats = f'normalized={strategy or "-"} chc={coherence} members={len(members)}'
    return '\t'.join([rep, TOOL, verdict, stats, f'{float(seconds):g}', error])


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--binary', required=True)
    parser.add_argument('--groups', type=Path, required=True)
    parser.add_argument('--timeout', required=True)
    parser.add_argument('--normalize', action='store_true',
                        help='retry inconclusive slices through the CRC normalization ladder')
    parser.add_argument('--symbol', required=True)
    parser.add_argument('--out', type=Path, required=True)
    parser.add_argument('--proof-dir', type=Path)
    parser.add_argument('specs', nargs='+')
    args = parser.parse_args()
    members = json.loads(args.groups.read_text())[args.symbol]
    if members[0] != args.symbol:
        raise SystemExit(f'{args.symbol} is not the representative of its group')
    cli_out = args.out.with_name('confluence.tsv')
    command = [args.binary, 'verify', 'confluence', '--timeout', args.timeout]
    if args.normalize:
        command.append('--normalize')
    command += ['--out', str(cli_out)]
    for symbol in members:
        command += ['--symbol', symbol]
    env = os.environ.copy()
    if args.proof_dir is not None:
        env['MFE_CAPTURE_DIR'] = str(args.proof_dir)
    code = subprocess.run(command+args.specs, env=env, stdin=subprocess.DEVNULL).returncode
    if code not in (0, 1):
        raise SystemExit(f'verify confluence exited {code}')
    row = job_row(cli_out.read_text().splitlines(), args.symbol, members)
    args.out.write_text('# spectec-termination-v1\tconfluence\n'+row+'\n')
    return code


if __name__ == '__main__':
    sys.exit(main())
