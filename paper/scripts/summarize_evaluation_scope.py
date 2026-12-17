"""Recompute manuscript statistics from the filtered matrix and archived audits."""
import argparse
import collections
import hashlib
import json
import statistics
from pathlib import Path

from evaluation_scope import SCOPE_PATH
from render_verification_figures import (PAPER, DEFAULT_DATA, PINNED_RESULTS_SHA256,
                                         TOOLS, read_tsv, write_text, write_tsv)


def main(data=DEFAULT_DATA):
    data = Path(data)
    meta = json.loads((data / 'metadata.json').read_text())
    pinned = meta['results_sha256'] == PINNED_RESULTS_SHA256
    assert hashlib.sha256((data / 'termination.tsv').read_bytes()).hexdigest() == meta['results_sha256']
    matrix = {r['symbol']: r for r in read_tsv(data / 'proof-matrix-order.tsv')}
    rows = [r for r in read_tsv(data / 'termination.tsv') if r['symbol'] in matrix]
    yes = {s for s, r in matrix.items() if any(r[t] == 'YES' for t in TOOLS)}
    maybe = {s for s, r in matrix.items() if any(r[t] == 'MAYBE' for t in TOOLS)}
    times = collections.defaultdict(list)
    tool_times = collections.defaultdict(list)
    for r in rows:
        if r['seconds'] in ('', 'None'):
            continue
        verdict = matrix[r['symbol']][r['tool']]
        seconds = float(r['seconds'])
        times[verdict].append(seconds)
        tool_times[r['tool'], verdict].append(seconds)

    audit_path = PAPER / 'evidence/2026-12-08-termination-maybe-audit'
    entries = [e for e in json.loads((audit_path / 'census.json').read_text())['entries']
               if e['symbol'] in matrix]
    if pinned:
        assert {e['symbol'] for e in entries} == maybe - yes
    audit_rows = [r for r in read_tsv(audit_path / 'census.tsv') if r['symbol'] in matrix]
    audit_fields = (audit_path / 'census.tsv').read_text().splitlines()[0].split('\t')
    write_tsv(data / 'scoped-source-audit.tsv', audit_fields, audit_rows)

    logs = [e for e in json.loads((PAPER / 'evidence/2026-12-06-termination-diagnosis/log-audit.json').read_text())
            if e['symbol'] in matrix and e['tool'] == 'aprove']
    flags = {}
    for flag in ('missing_yices', 'java_heap_or_other_oom'):
        selected = [e for e in logs if flag in e['flags']]
        flags[flag] = dict(attempts=len(selected), yes=sum(e['verdict'] == 'YES' for e in selected))
    flags['both'] = sum({'missing_yices', 'java_heap_or_other_oom'} <= set(e['flags']) for e in logs)
    sizes = read_tsv(data / 'fastest-proofs.tsv')
    ranges = {}
    for kind in ('function', 'relation'):
        for proved in (True, False):
            values = [int(r['ctrs_rules']) for r in sizes
                      if r['kind'] == kind and (r['symbol'] in yes) == proved]
            ranges[f'{kind}_{"proved" if proved else "unproved"}'] = [min(values), max(values)] if values else []
    report = dict(
        results_sha256=meta['results_sha256'],
        scope_sha256=hashlib.sha256(SCOPE_PATH.read_bytes()).hexdigest(),
        population=len(matrix), checks=len(rows), any_maybe=len(maybe),
        maybe_with_yes=len(maybe & yes), audit_definitions=len(entries),
        audit_by_kind=dict(collections.Counter(e['kind'] for e in entries)),
        audited_source_definitions=len({e.get('source_symbol', e['symbol']) for e in entries}),
        all_six_yes=sum(all(r[t] == 'YES' for t in TOOLS) for r in matrix.values()),
        raw_memory_cancellations=sum(r.get('recorded_verdict', r['verdict']) in {'RESOURCE_LIMIT', 'MEMORY_LIMIT'} for r in rows),
        reported_seconds=sum(map(sum, times.values())),
        reported_seconds_by_verdict={v: sum(xs) for v, xs in sorted(times.items())},
        maybe_median_seconds={t: statistics.median(xs) for (t, v), xs in sorted(tool_times.items()) if v == 'MAYBE'},
        aprove_log_flags=flags, slice_rule_ranges=ranges)
    if not pinned:
        # These archived audits describe the historical source and tool runs;
        # an overlap with the new MAYBE set is not a fresh audit of that set.
        report['historical_audit'] = dict(
            source='paper/evidence/2026-12-08-termination-maybe-audit',
            source_audited_in_current_scope=len(entries),
            current_unproved_maybe=len(maybe - yes),
            overlap=len({e['symbol'] for e in entries} & (maybe - yes)),
            covers_current_unproved_maybe=False,
            aprove_flags_source='paper/evidence/2026-12-06-termination-diagnosis')
    write_text(data / 'scope-statistics.json', json.dumps(report, indent=2) + '\n')
    print(json.dumps(report, indent=2))


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--data', type=Path, default=DEFAULT_DATA)
    main(parser.parse_args().data.resolve())
