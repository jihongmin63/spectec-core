#!/usr/bin/env python3
"""Build the MFE inputs for the warned-YES recheck of a confluence run.

For every job of SOURCE whose CRC verdict is YES and whose MFE output carries
Maude's "variable ... is used before it is bound" warning (mfe-warnings.tsv), copy
the exact feed the CLI piped to Maude (attempt-*/proofs/<pid>/input.maude) as
original.maude, and write fixed.maude: the same bytes except that each equational
condition `T1 = T2` whose one side holds variables not yet bound becomes the
matching condition `P := T` (P = that side, T = the other side).

Binding follows Maude, left to right: the equation's left-hand side binds its
variables, `P := T` binds those of P, and every other condition and the
right-hand side may only use bound variables. A rewrite is made only when the
pattern side is a variable or has a [ctor] head and the other side is fully bound;
anything else is reported as unfixable and the job is left out. The source run
is only read.
"""
import argparse
import csv
import hashlib
import json
from pathlib import Path
import re
import sys

VAR = re.compile(r'(?<![^\s(,])([^\s(),:]+):([A-Za-z][\w-]*)(?=[\s),]|$)')
STATEMENT = re.compile(r'^(\s*)(c?eq) (.*) \.$')
OP = re.compile(r'^\s*op (\S+) :.*->\s*\S+(?:\s+\[([^\]]*)\])?\s*\.$')


def split_top(text, sep):
    """Split TEXT at SEP occurrences outside parentheses."""
    parts, depth, start, i = [], 0, 0, 0
    while i < len(text):
        ch = text[i]
        if ch == '(':
            depth += 1
        elif ch == ')':
            depth -= 1
        elif depth == 0 and text.startswith(sep, i):
            parts.append(text[start:i])
            i += len(sep)
            start = i
            continue
        i += 1
    parts.append(text[start:])
    return parts


def variables(term):
    return {f'{m[1]}:{m[2]}' for m in VAR.finditer(term)}


def head(term):
    term = term.strip()
    return term.split('(', 1)[0] if '(' in term else term


def fix_statement(kind, body, ctors):
    """Return (new body, [(fragment index, before, after)], problems)."""
    if kind == 'eq':
        sides = split_top(body, ' = ')
        if len(sides) != 2:
            return body, [], [f'cannot split equation: {body[:80]}']
        lhs, rhs = sides
        unbound = variables(rhs) - variables(lhs)
        return body, [], ([f'rhs uses unbound {sorted(unbound)}'] if unbound else [])
    head_part = split_top(body, ' if ')
    if len(head_part) != 2:
        return body, [], [f'cannot split condition: {body[:80]}']
    equation, condition = head_part
    sides = split_top(equation, ' = ')
    if len(sides) != 2:
        return body, [], [f'cannot split equation: {equation[:80]}']
    lhs, rhs = sides
    bound = variables(lhs)
    fragments = split_top(condition, ' /\\ ')
    changes, problems, out = [], [], []
    for index, fragment in enumerate(fragments):
        match = split_top(fragment, ' := ')
        if len(match) == 2:
            pattern, term = match
            if variables(term) - bound:
                problems.append(f'fragment {index}: matching subject uses unbound {sorted(variables(term) - bound)}')
            bound |= variables(pattern)
            out.append(fragment)
            continue
        equal = split_top(fragment, ' = ')
        if len(equal) == 2:
            left, right = equal
            free_left, free_right = variables(left) - bound, variables(right) - bound
            if not free_left and not free_right:
                out.append(fragment)
                continue
            if free_left and free_right:
                problems.append(f'fragment {index}: both sides unbound')
                out.append(fragment)
                continue
            pattern, term = (right, left) if free_right else (left, right)
            if not (VAR.fullmatch(pattern.strip()) or head(pattern) in ctors):
                problems.append(f'fragment {index}: pattern head {head(pattern)!r} is not a constructor')
                out.append(fragment)
                continue
            new = f'{pattern.strip()} := {term.strip()}'
            changes.append((index, fragment, new))
            bound |= variables(pattern)
            out.append(new)
            continue
        if variables(fragment) - bound:
            problems.append(f'fragment {index}: non-equational condition uses unbound {sorted(variables(fragment) - bound)}')
        out.append(fragment)
    if variables(rhs) - bound:
        problems.append(f'rhs uses unbound {sorted(variables(rhs) - bound)}')
    return f'{equation} if {" /\\ ".join(out)}', changes, problems


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('source', type=Path, help='confluence run directory (read only)')
    parser.add_argument('warnings', type=Path, help='mfe-warnings.tsv of that run')
    parser.add_argument('out', type=Path, help='new inputs directory')
    args = parser.parse_args()
    rows = [r for r in csv.DictReader(args.warnings.open(), delimiter='\t')
            if r['verdict'] == 'YES' and int(r['warnings']) > 0]
    results = {r['symbol']: r for r in csv.DictReader((args.source/'results.tsv').open(), delimiter='\t')}
    args.out.mkdir(parents=True)
    manifest, failures = [], 0
    change_rows = []
    for row in rows:
        index, rep = int(row['index']), row['representative']
        result = json.loads((args.source/f'tools/mfe/jobs/{index:04d}/result.json').read_text())
        feeds = sorted((args.source/result['attempt']/'proofs').glob('*/input.maude'))
        if len(feeds) != 1:
            sys.exit(f'{rep}: expected one captured feed, found {len(feeds)}')
        original = feeds[0].read_text()
        ctors = set()
        for line in original.splitlines():
            m = OP.match(line)
            if m and m[2] and 'ctor' in m[2].split():
                ctors.add(m[1])
        lines, problems, changed_heads, changed_vars = [], [], set(), set()
        for number, line in enumerate(original.split('\n'), 1):
            m = STATEMENT.match(line)
            if not m:
                lines.append(line)
                continue
            indent, kind, body = m.groups()
            new_body, changes, issues = fix_statement(kind, body, ctors)
            problems += [f'line {number}: {p}' for p in issues]
            for fragment_index, before, after in changes:
                lhs = split_top(split_top(body, ' if ')[0], ' = ')[0]
                changed_heads.add(head(lhs))
                pattern = after.split(' := ', 1)[0]
                change_rows.append(dict(index=index, representative=rep, line=number, statement_head=head(lhs),
                                        fragment=fragment_index, before=before, after=after))
            lines.append(f'{indent}{kind} {new_body} .')
        fixed = '\n'.join(lines)
        job = args.out/f'{index:04d}'
        job.mkdir()
        (job/'original.maude').write_text(original)
        (job/'fixed.maude').write_text(fixed)
        warned_heads = set(filter(None, row['statements'].split(',')))
        ok = not problems and warned_heads <= changed_heads
        failures += not ok
        manifest.append(dict(index=index, representative=rep, members=int(row['members']),
                             source_attempt=result['attempt'], source_seconds=float(results[rep]['seconds']),
                             source_peak_rss_bytes=int(results[rep]['peak_rss_bytes']),
                             source_feed=str(feeds[0]),
                             original_sha256=hashlib.sha256(original.encode()).hexdigest(),
                             fixed_sha256=hashlib.sha256(fixed.encode()).hexdigest(),
                             changed_statements=len({(c['line']) for c in change_rows if c['index'] == index}),
                             changed_fragments=sum(1 for c in change_rows if c['index'] == index),
                             warned_heads=sorted(warned_heads), changed_heads=sorted(changed_heads),
                             problems=problems, ok=ok))
    (args.out/'manifest.json').write_text(json.dumps(manifest, indent=1)+'\n')
    with (args.out/'changes.tsv').open('w', newline='') as stream:
        writer = csv.DictWriter(stream, fieldnames=list(change_rows[0]), delimiter='\t', lineterminator='\n')
        writer.writeheader()
        writer.writerows(change_rows)
    print(f'{len(manifest)} jobs, {len(change_rows)} rewritten conditions, {failures} not ok')
    for entry in manifest:
        if not entry['ok']:
            print(entry['representative'], entry['warned_heads'], entry['changed_heads'], entry['problems'][:3])
    return 1 if failures else 0


if __name__ == '__main__':
    sys.exit(main())
