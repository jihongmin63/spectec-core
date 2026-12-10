#!/usr/bin/env python3
"""Classification and joint records for check_diff_p4.sh (execution validation).

The interpreter's `p4 typecheck` and the executable CTRS's `rewrite run --p4`
run the same P4 specification on the same corpus.  This module turns their raw
outputs into per-program statuses, and the per-phase TSVs into one joint record
(joint.tsv) and the counts of the paper's validation table (summary.json).

Interpreter statuses (`p4 typecheck --color never`, combined stdout+stderr):

  PASS         exit 0 and "Typechecker succeeded"
  REJECT       exit 1, an ordinary rejection by the specification
  TIMEOUT      killed by the harness timeout (exit 124/137)       -- unresolved
  PARSE_ERROR  the P4 front end rejected the program text         -- unresolved
  ERROR        crash, preprocessor or configuration failure,
               or any other exit status                           -- unresolved

The preprocessor check comes before PASS: when cc1 fails (a missing file or
include) the interpreter typechecks an empty program and still prints
"Typechecker succeeded" with exit 0.

Maude statuses (`rewrite run --p4`, one `=== <file> ===` block per program):
OK (reduced to a result), STUCK (normal form still has defined symbols),
TIMEOUT, ERROR (front end or Maude failure), OTHER (unrecognized output).
Value comparison (`--check-p4`, interpreter PASS and Maude OK only): MATCH,
MISMATCH, DECODE_ERROR, INTERP_FAIL, NOT_REDUCED, TIMEOUT, UNKNOWN.
"""
import argparse
import hashlib
import json
from pathlib import Path
import re
import sys

INTERP_STATUSES = ('PASS', 'REJECT', 'TIMEOUT', 'PARSE_ERROR', 'ERROR')
MAUDE_STATUSES = ('OK', 'STUCK', 'TIMEOUT', 'ERROR', 'OTHER')
MATCH_STATUSES = ('MATCH', 'MISMATCH', 'DECODE_ERROR', 'INTERP_FAIL', 'NOT_REDUCED', 'TIMEOUT', 'UNKNOWN')

TIMEOUT_CODES = (124, 137)
PREPROCESS = re.compile(r'fatal error:|No such file or directory', re.IGNORECASE)
PARSE = re.compile(r'\[task-parse\]|\bparse error\b|\bsyntax error\b|Lexer\.Error', re.IGNORECASE)
CRASH = re.compile(r'Unhandled exception:|Uncaught exception:|Runtime error:|Fatal error:|Sys_error'
                   r'|\[internal\]|\[config\]|Stack overflow|Out of memory')
HEADER = re.compile(r'^=== (.*) ===$')


def classify_interp(rc, output):
    """One interpreter run: exit status and combined output."""
    if rc in TIMEOUT_CODES:
        return 'TIMEOUT'
    if PREPROCESS.search(output):
        return 'ERROR'
    if rc == 0 and 'Typechecker succeeded' in output:
        return 'PASS'
    if PARSE.search(output):
        return 'PARSE_ERROR'
    if rc != 1 or CRASH.search(output):
        return 'ERROR'
    return 'REJECT'


def classify_maude(block):
    """One program's block of `rewrite run` output."""
    lines = block.splitlines()
    if any(line.startswith('FAIL (stuck)') for line in lines):
        return 'STUCK'
    if any(line.startswith('result: ') for line in lines):
        return 'OK'
    if any(line.strip() == 'TIMEOUT' for line in lines):
        return 'TIMEOUT'
    if any(line.startswith('ERROR:') for line in lines):
        return 'ERROR'
    return 'OTHER'


def classify_match(block):
    """One program's block of `rewrite run --check-p4` output: the comparison is
    the last `result:` line (the reduced term's own `result:` line precedes it)."""
    results = [line for line in block.splitlines() if line.startswith('result: ')]
    last = results[-1][len('result: '):] if results else ''
    for prefix, status in (('MATCH', 'MATCH'), ('MISMATCH', 'MISMATCH'), ('decode error', 'DECODE_ERROR'),
                           ('interp FAILED', 'INTERP_FAIL'), ('not reduced', 'NOT_REDUCED')):
        if last.startswith(prefix):
            return status
    return 'UNKNOWN'


def split_blocks(stdout, files):
    """Each file's block of a batched run, or None when the output does not hold
    exactly one block per file.  A single-source run prints no header."""
    if len(files) == 1 and not any(HEADER.match(line) for line in stdout.splitlines()):
        return [stdout]
    blocks, label = {}, None
    for line in stdout.splitlines():
        header = HEADER.match(line)
        if header:
            label = header[1]
            if label in blocks:
                return None
            blocks[label] = []
        elif label is not None:
            blocks[label].append(line)
    if set(blocks) != set(files):
        return None
    return ['\n'.join(blocks[f]) for f in files]


def classify_batch(kind, rc, stdout, files):
    """Statuses for a batched run, or None when the batch must be retried per file."""
    if rc in TIMEOUT_CODES:
        return None
    blocks = split_blocks(stdout, files)
    if blocks is None:
        return None
    classify = classify_maude if kind == 'maude' else classify_match
    return [classify(block) for block in blocks]


def classify_single(kind, rc, stdout):
    """Status of a one-program run."""
    if rc in TIMEOUT_CODES:
        return 'TIMEOUT'
    status = (classify_maude if kind == 'maude' else classify_match)(stdout)
    if kind == 'maude' and status == 'OTHER' and rc not in (0, 1):
        return 'ERROR'
    return status


def read_tsv(path):
    """status \\t program \\t seconds rows, keyed by program (last row wins)."""
    rows = {}
    if Path(path).exists():
        for line in Path(path).read_text().splitlines():
            if line:
                status, program, *rest = line.split('\t')
                rows[program] = (status, int(rest[0]) if rest and rest[0] else 0)
    return rows


def spec_tree_sha256(root):
    """SHA-256 of `sha256sum`-style lines over the spec files, sorted by
    relative path -- the definition the termination snapshot records."""
    root = Path(root)
    lines = ''.join(f'{hashlib.sha256(p.read_bytes()).hexdigest()}  {p.relative_to(root)}\n'
                    for p in sorted(root.rglob('*.spectec')))
    return hashlib.sha256(lines.encode()).hexdigest()


def file_sha256(path):
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()


def joint_rows(corpus, interp, maude, match):
    rows = []
    for program in corpus:
        i_status, i_secs = interp.get(program, ('MISSING', 0))
        m_status, m_secs = maude.get(program, ('MISSING', 0))
        value = match.get(program, ('MISSING', 0))[0] if (i_status, m_status) == ('PASS', 'OK') else '-'
        rows.append(dict(program=program, corpus_dir=Path(program).parent.name, interp_status=i_status,
                         interp_secs=i_secs, maude_status=m_status, maude_secs=m_secs, value_match=value))
    return rows


def summarize(rows):
    """The validation table's populations, kept separate: interpreter success,
    ordinary rejection, and unresolved interpreter outcomes."""
    def count(pred):
        return sum(1 for r in rows if pred(r))
    success = [r for r in rows if r['interp_status'] == 'PASS']
    rejection = [r for r in rows if r['interp_status'] == 'REJECT']
    maude_error = ('ERROR', 'OTHER', 'MISSING')
    ok = [r for r in success if r['maude_status'] == 'OK']
    return dict(
        programs=len(rows),
        interp_success=dict(
            checked=len(success),
            maude_ok=len(ok),
            value_match=sum(r['value_match'] == 'MATCH' for r in ok),
            value_mismatch=sum(r['value_match'] == 'MISMATCH' for r in ok),
            value_unresolved=sum(r['value_match'] not in ('MATCH', 'MISMATCH') for r in ok),
            maude_stuck=sum(r['maude_status'] == 'STUCK' for r in success),
            maude_timeout=sum(r['maude_status'] == 'TIMEOUT' for r in success),
            maude_error=sum(r['maude_status'] in maude_error for r in success)),
        interp_ordinary_rejection=dict(
            checked=len(rejection),
            maude_stuck_agree=sum(r['maude_status'] == 'STUCK' for r in rejection),
            maude_ok_disagree=sum(r['maude_status'] == 'OK' for r in rejection),
            maude_timeout=sum(r['maude_status'] == 'TIMEOUT' for r in rejection),
            maude_error=sum(r['maude_status'] in maude_error for r in rejection)),
        interp_unresolved=dict(
            timeout=count(lambda r: r['interp_status'] == 'TIMEOUT'),
            parse_error=count(lambda r: r['interp_status'] == 'PARSE_ERROR'),
            error=count(lambda r: r['interp_status'] in ('ERROR', 'MISSING'))))


def write_joint(path, rows):
    columns = ('program', 'corpus_dir', 'interp_status', 'interp_secs', 'maude_status', 'maude_secs', 'value_match')
    Path(path).write_text('\t'.join(columns) + '\n'
                          + ''.join('\t'.join(str(r[c]) for c in columns) + '\n' for r in rows))


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    sub = parser.add_subparsers(dest='cmd', required=True)
    p = sub.add_parser('interp', help='classify one interpreter run')
    p.add_argument('rc', type=int)
    p.add_argument('output', type=Path)
    for kind in ('maude', 'match'):
        p = sub.add_parser(kind, help=f'classify a {kind} run (exit 3: retry per file)')
        p.add_argument('rc', type=int)
        p.add_argument('stdout', type=Path)
        p.add_argument('files', nargs='+')
    p = sub.add_parser('summarize', help='write joint.tsv and summary.json')
    p.add_argument('--out-dir', type=Path, required=True)
    p.add_argument('--corpus', type=Path, required=True)
    p.add_argument('--spec-root', type=Path, required=True)
    p.add_argument('--binary', type=Path, required=True)
    p.add_argument('--git-commit', required=True)
    p.add_argument('--settings', default='{}', help='JSON object of harness settings to record')
    args = parser.parse_args(argv)

    if args.cmd == 'interp':
        print(classify_interp(args.rc, args.output.read_text(errors='replace')))
    elif args.cmd in ('maude', 'match'):
        stdout = args.stdout.read_text(errors='replace')
        if len(args.files) == 1:
            print(classify_single(args.cmd, args.rc, stdout))
        else:
            statuses = classify_batch(args.cmd, args.rc, stdout, args.files)
            if statuses is None:
                return 3
            print('\n'.join(statuses))
    else:
        out = args.out_dir
        corpus = [line for line in args.corpus.read_text().splitlines() if line]
        rows = joint_rows(corpus, read_tsv(out/'interp.tsv'), read_tsv(out/'maude.tsv'), read_tsv(out/'match.tsv'))
        write_joint(out/'joint.tsv', rows)
        summary = dict(spec_tree_sha256=spec_tree_sha256(args.spec_root), git_commit=args.git_commit,
                       binary_sha256=file_sha256(args.binary), settings=json.loads(args.settings),
                       **summarize(rows))
        (out/'summary.json').write_text(json.dumps(summary, indent=2) + '\n')
        print(json.dumps(summary, indent=2))
    return 0


if __name__ == '__main__':
    sys.exit(main())
