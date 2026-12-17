#!/usr/bin/env python3
"""Render checker-result TeX macros from one completed evaluation snapshot."""
import argparse
import collections
import csv
import json
from pathlib import Path


PAPER = Path(__file__).resolve().parents[1]
DEFAULT_DATA = PAPER / 'data/evaluation-2026-12-15-builtin-rules'
DATA_ROOT = PAPER / 'data'
EVIDENCE_ROOT = PAPER / 'evidence'
TOOLS = (('aprove', 'AProVE'), ('natt', 'NaTT'), ('nattpp', 'NaTT++'),
         ('muterm', 'MU-TERM'), ('nti', 'NTI'), ('mint', 'Mint'))
KINDS = ('function', 'relation')


def read_tsv(path):
    with path.open(newline='') as stream:
        return list(csv.DictReader(stream, delimiter='\t'))


def count_at(report, field, threshold):
    return sum(int(report['kinds'][kind][field][str(threshold)]) for kind in KINDS)


def render(data):
    term = data / 'termination'
    crc = data / 'confluence'
    t = json.loads((term / 'verification-figures.json').read_text())
    c = json.loads((crc / 'outcome-summary.json').read_text())
    tm = json.loads((term / 'metadata.json').read_text())
    cm = json.loads((crc / 'metadata.json').read_text())
    matrix = read_tsv(term / 'proof-matrix-order.tsv')
    term_outcomes = read_tsv(term / 'size-time-outcomes.tsv')
    crc_outcomes = read_tsv(crc / 'definition-outcomes.tsv')
    crc_times = read_tsv(crc / 'crc-size-time-outcomes.tsv')
    if t['cutoff'] != tm['cutoff'] or c['cutoff'] != cm['cutoff']:
        raise ValueError('Renderer summaries do not match snapshot metadata')
    if int(tm['checker_limit_seconds']) != int(cm['checker_limit_seconds']):
        raise ValueError('Termination and CRC checker limits differ')
    limit = int(tm['checker_limit_seconds'])
    if 'timing' not in c:
        raise ValueError('CRC timing summary is unavailable; do not invent elapsed times')
    population = sum(t['kinds'][kind]['total'] for kind in KINDS)
    if population != c['population'] or population != 868:
        raise ValueError('Termination and CRC evaluation populations differ')
    if any(len(rows) != population for rows in (matrix, term_outcomes, crc_outcomes)):
        raise ValueError('Rendered definition rows are incomplete')
    if any(len({r['symbol'] for r in rows}) != population
           for rows in (matrix, term_outcomes, crc_outcomes)):
        raise ValueError('Rendered definition identities are duplicated')
    if {r['symbol'] for r in matrix} != {r['symbol'] for r in crc_outcomes}:
        raise ValueError('Rendered definition identities differ')
    if {r['symbol'] for r in term_outcomes} != {r['symbol'] for r in matrix}:
        raise ValueError('Termination outcome identities differ')
    if sum(c['kinds'][kind]['population'] for kind in KINDS) != population:
        raise ValueError('CRC kind populations differ')

    tool_yes = collections.Counter()
    tool_status = collections.Counter()
    for kind in KINDS:
        for tool, _ in TOOLS:
            counts = t['kinds'][kind]['tool_counts'][tool]
            observed = collections.Counter(row[tool] for row in matrix if row['kind'] == kind)
            if observed != collections.Counter({k: v for k, v in counts.items() if v}):
                raise ValueError(f'Termination status counts differ for {kind}/{tool}')
            tool_yes[tool] += counts.get('YES', 0)
            tool_status.update(counts)
    all_six = sum(all(row[tool] == 'YES' for tool, _ in TOOLS) for row in matrix)
    term_union = sum(t['kinds'][kind]['proved'] for kind in KINDS)
    if term_union != sum(any(row[tool] == 'YES' for tool, _ in TOOLS) for row in matrix):
        raise ValueError('Termination union disagrees with proof matrix')
    crc_counts = collections.Counter()
    for kind in KINDS:
        crc_counts.update(c['kinds'][kind]['counts'])
    if sum(crc_counts.values()) != population:
        raise ValueError('CRC status counts do not cover the population')
    crc_by_symbol = {row['symbol']: row for row in crc_outcomes}
    if collections.Counter(row['verdict'] for row in crc_outcomes) != \
       collections.Counter({k: v for k, v in crc_counts.items() if v}):
        raise ValueError('CRC status counts disagree with definition outcomes')
    maybe_groups = len({r['representative'] for r in crc_outcomes if r['verdict'] == 'MAYBE'})
    term_omitted = sum(not r['display_seconds'] for r in term_outcomes)
    crc_omitted = population - sum(bool(r['display_seconds']) for r in crc_times)
    if len({r['symbol'] for r in crc_times}) != len(crc_times) or \
       not {r['symbol'] for r in crc_times} <= set(crc_by_symbol):
        raise ValueError('CRC size-time rows are duplicated or out of scope')

    values = dict(
        Population=population,
        FunctionPopulation=t['kinds']['function']['total'],
        RelationPopulation=t['kinds']['relation']['total'],
        CheckerLimit=limit,
        TermUnion=term_union,
        TermCoverage=f'{100 * term_union / population:.1f}',
        TermFunctionProved=t['kinds']['function']['proved'],
        TermRelationProved=t['kinds']['relation']['proved'],
        TermAllSix=all_six,
        TermMemory=tool_status['MEMORY_LIMIT'],
        TermNo=tool_status['NO'],
        TermError=tool_status['ERROR'],
        TermHarnessTimeout=tool_status['HARNESS_TIMEOUT'],
        TermAnsweredAtSixty=count_at(t, 'answered_at_seconds', 60),
        TermProvedAtSixty=count_at(t, 'at_seconds', 60),
        TermAnsweredAtLimit=count_at(t, 'answered_at_seconds', limit),
        TermProvedAtLimit=count_at(t, 'at_seconds', limit),
        TermScatterOmitted=term_omitted,
        CrcGroups=c['planned_jobs'],
        CrcRecordedGroups=c['recorded_jobs'],
        CrcYes=crc_counts['YES'],
        CrcCoverage=f"{100 * crc_counts['YES'] / population:.1f}",
        CrcFunctionYes=c['kinds']['function']['counts']['YES'],
        CrcRelationYes=c['kinds']['relation']['counts']['YES'],
        CrcMaybe=crc_counts['MAYBE'],
        CrcMaybeGroups=maybe_groups,
        CrcTimeout=crc_counts['TIMEOUT'],
        CrcMemory=crc_counts['MEMORY_LIMIT'],
        CrcNo=crc_counts['NO'],
        CrcError=crc_counts['ERROR'],
        CrcHarnessTimeout=crc_counts['HARNESS_TIMEOUT'],
        CrcInconclusive=crc_counts['Inconclusive'],
        CrcPending=crc_counts['Pending'],
        CrcDecidedAtSixty=sum(c['timing'][kind]['decided_at_seconds']['60'] for kind in KINDS),
        CrcDecidedAtLimit=sum(c['timing'][kind]['decided_at_seconds'][str(limit)] for kind in KINDS),
        CrcScatterOmitted=crc_omitted,
    )
    lines = ['% Generated by scripts/render_builtin_manuscript_statistics.py.',
             '% Counts describe the selected checker snapshot; source audits remain historical.']
    lines.extend(rf'\def\builtin{name}{{{value}}}' for name, value in values.items())
    tool_rows = [rf'  {label} & {tool_yes[tool]} \\' for tool, label in TOOLS]
    lines.extend([r'\def\builtinTermToolRows{%', *tool_rows, '}'])
    return '\n'.join(lines) + '\n'


def main(data, out):
    data = Path(data).resolve()
    out = Path(out).resolve()
    if ((out.is_relative_to(DATA_ROOT.resolve()) and
         not out.is_relative_to(DEFAULT_DATA.resolve())) or
        out.is_relative_to(EVIDENCE_ROOT.resolve())):
        raise ValueError('Refusing to overwrite a historical data or evidence tree')
    content = render(data)
    out.parent.mkdir(parents=True, exist_ok=True)
    if not out.exists() or out.read_text() != content:
        out.write_text(content)
    print(out)


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--data', type=Path, default=DEFAULT_DATA)
    parser.add_argument('--out', type=Path, required=True)
    args = parser.parse_args()
    main(args.data, args.out)
