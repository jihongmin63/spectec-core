#!/usr/bin/env python3
"""Assemble verified builtin remeasurements into a new, non-overwriting snapshot."""
import argparse
import collections
import hashlib
import json
from pathlib import Path
import tempfile

from classify_crc_maybe import pairs
from evaluation_results import merge_results, reported_verdict, MEMORY_LIMIT_BYTES
from render_verification_figures import read_tsv, write_tsv, write_text

ROOT = Path(__file__).resolve().parents[2]
OLD = ROOT / 'paper/data/evaluation-2026-12-15'
RUN = ROOT / 'sweeps/builtin-rules-20261215'
TOOLS = {'aprove', 'natt', 'nattpp', 'muterm', 'nti', 'mint'}

def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()

def dump(path, obj):
    write_text(path, json.dumps(obj, indent=2, ensure_ascii=False) + '\n')

def unique_rows(rows, key):
    indexed = {row[key]: row for row in rows}
    if len(indexed) != len(rows):
        raise ValueError(f'Duplicate {key} in measurement input')
    return indexed

def check_run_manifest(mode):
    manifest = json.loads((RUN / mode / 'manifest.json').read_text())
    for item in manifest['files'] + manifest['external_tools']:
        assert sha(ROOT / item['path']) == item['sha256'], item['path']

def crc_details(run, index, row, members):
    """Preserve harness failures even when no complete CLI member table exists."""
    result = json.loads((run / f'tools/mfe/jobs/{index:04d}/result.json').read_text())
    assert (result['symbol'], result['verdict'], result['finished_at']) == (
        row['symbol'], row['verdict'], row['finished_at'])
    if result['stats'] == '-':
        assert row['verdict'] in {'RESOURCE_LIMIT', 'HARNESS_TIMEOUT', 'ERROR'}
        if row['verdict'] == 'RESOURCE_LIMIT':
            assert (run / result['attempt'] / 'resource-limit.json').is_file()
        return dict(normalized='-', chc='-', members=str(len(members)))
    stats = dict(part.split('=', 1) for part in result['stats'].split())
    assert int(stats['members']) == len(members) and stats['normalized'] == '-'
    rows = [line.split('\t') for line in (run / result['attempt'] / 'confluence.tsv').read_text().splitlines()]
    assert len(rows) == len(members) and {r[0] for r in rows} == set(members)
    for r in rows:
        assert len(r) in (4, 5)
        verdict = 'ERROR' if r[1].startswith('ERROR: ') else r[1]
        assert verdict == row['verdict']
        assert r[4:] == ([] if r[0] == members[0] else ['=' + members[0]])
    return stats

def assemble(out, final):
    post = RUN / 'postpatch'
    assert (post / 'validation-approved.json').is_file()
    for mode in ['termination', 'confluence']:
        assert json.loads((RUN / mode / 'progress.json').read_text())['state'] == 'complete'
        check_run_manifest(mode)
    comparison = json.loads((RUN / 'prepatch/published-feed-comparison.json').read_text())
    assert comparison['crc_matched'] == comparison['trs_matched'] == 868
    before_rows = json.loads((RUN / 'prepatch/feeds.json').read_text())
    after_rows = json.loads((post / 'feeds.json').read_text())
    before = unique_rows(before_rows, 'symbol')
    after = unique_rows(after_rows, 'symbol')
    groups = json.loads((post / 'groups.json').read_text())
    assert len(before_rows) == len(after_rows) == 868 and set(before) == set(after)
    affected = {s for s in after if any(before[s][k] != after[s][k]
                for k in ['slice_sha256', 'trs_sha256'])}
    inputs = out / 'inputs'; inputs.mkdir()
    sources = {}
    def capture(path, name):
        target = inputs / name
        assert not target.exists()
        target.write_bytes(path.read_bytes())
        sources[name] = {'path': str(path.relative_to(ROOT)), 'sha256': sha(target)}
        dump(inputs / 'sources.json', sources)
        return target
    def table(path, name):
        return read_tsv(capture(path, name))
    for source, name in [
        (OLD / 'inputs/sources.json', 'baseline-sources.json'),
        (OLD / 'inputs/evaluation-scope.json', 'evaluation-scope.json'),
        (RUN / 'prepatch/published-feed-comparison.json', 'baseline-feed-comparison.json'),
        (RUN / 'prepatch/feeds.json', 'baseline-feeds.json'),
        (post / 'feeds.json', 'updated-feeds.json'),
        (post / 'manifest.json', 'translator-manifest.json'),
        (post / 'validation-approved.json', 'validation-approved.json'),
    ]:
        capture(source, name)
    for mode in ['termination', 'confluence']:
        for name in ['config.json', 'manifest.json', 'progress.json']:
            capture(RUN / mode / name, mode + '-' + name)
    definitions = table(OLD / 'termination/definitions.tsv', 'baseline-definitions.tsv')
    by_symbol = unique_rows(definitions, 'symbol')
    assert len(definitions) == 1020
    original = table(OLD / 'termination/raw-termination.tsv', 'baseline-termination.tsv')
    updates = table(RUN / 'termination/results.tsv', 'updated-termination.tsv')
    assert {(r['symbol'], r['tool']) for r in updates} == {(s, t) for s in affected for t in TOOLS}
    measured = merge_results(original, updates)
    assert len(measured) == 6120
    assert sum(r['symbol'] in after for r in measured) == 5208
    for d in definitions:
        if d['symbol'] in after:
            assert int(d['ctrs_rules']) == before[d['symbol']]['rules']
            d['ctrs_rules'] = str(after[d['symbol']]['rules'])
    term = out / 'termination'; term.mkdir()
    write_tsv(term / 'definitions.tsv', list(definitions[0]), definitions)
    write_tsv(term / 'raw-termination.tsv', list(measured[0]), measured)
    reported = [dict(r, verdict=reported_verdict(r), recorded_verdict=r['verdict']) for r in measured]
    write_tsv(term / 'termination.tsv', list(reported[0]), reported)
    capture(OLD / 'termination/metadata.json', 'baseline-termination-metadata.json')
    spec_paths = sorted(p.relative_to(post / 'spec') for p in (post / 'spec').rglob('*.spectec') if p.is_file())
    assert len(spec_paths) == 103
    assert all(sha(post / 'spec' / p) == sha(RUN / 'prepatch/spec' / p) for p in spec_paths)
    spec_hashes = [(str(p), sha(post / 'spec' / p)) for p in spec_paths]
    spec_digest = hashlib.sha256(json.dumps(spec_hashes, separators=(',', ':')).encode()).hexdigest()
    meta = dict(cutoff=max(r['finished_at'] for r in measured), state='complete',
                recorded_rows=len(measured), planned_rows=len(definitions)*6,
                in_scope_rows=5208, in_scope_definitions=868,
                checker_limit_seconds=1800, memory_limit_bytes=MEMORY_LIMIT_BYTES,
                definitions_sha256=sha(term / 'definitions.tsv'), results_sha256=sha(term / 'termination.tsv'),
                raw_results_sha256=sha(term / 'raw-termination.tsv'), translator_revision='mixed; see inputs/sources.json',
                builtin_remeasured_pairs=len(updates), builtin_reused_scope_pairs=5208-len(updates),
                spec_sha256=spec_digest, spec_hash_format='SHA256(compact JSON sorted [relative path, file SHA256] pairs)',
                baseline_metadata='../inputs/baseline-termination-metadata.json',
                provenance='../inputs/sources.json',
                reporting_rule='MEMORY_LIMIT for peak RSS >= 32 GiB or recorded memory-monitor cancellation; raw verdicts retained.')
    dump(term / 'metadata.json', meta)

    old_groups = json.loads(capture(OLD / 'confluence/groups.json', 'baseline-crc-groups.json').read_text())
    old_rows = unique_rows(table(OLD / 'confluence/confluence.tsv', 'baseline-crc.tsv'), 'symbol')
    old_jobs = unique_rows(table(OLD / 'confluence/jobs.tsv', 'baseline-crc-jobs.tsv'), 'representative')
    old_pending = table(OLD / 'inputs/crc-pending-pairs.tsv', 'baseline-crc-pending-pairs.tsv')
    assert set(old_rows) == set(old_jobs) == set(old_groups)
    new_rows = unique_rows(table(RUN / 'confluence/results.tsv', 'updated-crc.tsv'), 'symbol')
    config = json.loads((RUN / 'confluence/config.json').read_text())
    expected_reps = {rep for rep, members in groups.items() if affected.intersection(members)}
    assert len(config['symbols']) == len(set(config['symbols']))
    assert set(new_rows) == expected_reps == set(config['symbols'])
    old_by_hash = {before[rep]['slice_sha256']: rep for rep in old_groups}
    assert len(old_by_hash) == len(old_groups)
    crc_rows = []; jobs = []; pending = []; origins = []; seen = set()
    for rep, members in groups.items():
        assert members[0] == rep and not seen.intersection(members)
        seen.update(members)
        assert len({after[s]['slice_sha256'] for s in members}) == 1
        assert len({after[s]['rules'] for s in members}) == 1
        if rep in new_rows:
            raw = dict(new_rows[rep])
            index = config['symbols'].index(rep)
            details = crc_details(RUN / 'confluence', index, raw, members)
            result = json.loads((RUN / f'confluence/tools/mfe/jobs/{index:04d}/result.json').read_text())
            logs = list((RUN / 'confluence' / result['attempt'] / 'proofs').glob('*/stdout.log'))
            if reported_verdict(raw) == 'MAYBE':
                assert len(logs) == 1
                found = list(pairs(logs[0].read_text()))
                assert found, f'MAYBE without pending pair evidence: {rep}'
                pending.extend(dict(representative=rep, pair=name, kind=kind, body=body,
                                    log=str(logs[0].relative_to(ROOT)), log_sha256=sha(logs[0]))
                               for kind, name, body in found)
            origin = 'remeasured'; source_rep = rep
        else:
            assert all(before[s]['slice_sha256'] == after[s]['slice_sha256'] for s in members)
            source_rep = old_by_hash[after[rep]['slice_sha256']]
            raw = dict(old_rows[source_rep]); raw['verdict'] = raw.pop('recorded_verdict')
            raw['symbol'] = rep
            details = old_jobs[source_rep]
            pending.extend(dict(p, representative=rep) for p in old_pending if p['representative'] == source_rep)
            origin = 'reused-byte-identical'
        assert details['normalized'] == '-'
        verdict = reported_verdict(raw)
        crc_rows.append(dict(raw, verdict=verdict, recorded_verdict=raw['verdict']))
        jobs.append(dict(representative=rep, kind=by_symbol[rep]['kind'], ctrs_rules=after[rep]['rules'],
                         members=len(members), verdict=verdict, normalized='-', chc=details['chc'],
                         seconds=raw['seconds'], wall_seconds=raw['wall_seconds'], finished_at=raw['finished_at']))
        origins.append(dict(representative=rep, source=origin, source_representative=source_rep,
                            input_sha256=after[rep]['slice_sha256']))
    assert seen == set(after)
    crc = out / 'confluence'; crc.mkdir()
    write_tsv(crc / 'definitions.tsv', list(definitions[0]), [d for d in definitions if d['symbol'] in seen])
    write_tsv(crc / 'confluence.tsv', list(crc_rows[0]), crc_rows)
    write_tsv(crc / 'jobs.tsv', list(jobs[0]), jobs)
    write_tsv(crc / 'result-origins.tsv', list(origins[0]), origins)
    dump(crc / 'groups.json', groups)
    dump(crc / 'metadata.json', dict(run=str(final.relative_to(ROOT)), state='complete',
        cutoff=max(r['finished_at'] for r in crc_rows), recorded_jobs=len(groups), planned_jobs=len(groups),
        recorded_definitions=868, definitions=868, checker_limit_seconds=1800, memory_limit_bytes=MEMORY_LIMIT_BYTES,
        termination_snapshot=str((final / 'termination').relative_to(ROOT)), normalization_mode='direct',
        translator_revision='mixed; see result-origins.tsv and inputs/sources.json', provenance='../inputs/sources.json',
        definitions_sha256=sha(crc / 'definitions.tsv'), results_sha256=sha(crc / 'confluence.tsv'),
        groups_sha256=sha(crc / 'groups.json'), jobs_sha256=sha(crc / 'jobs.tsv'),
        remeasured_groups=len(new_rows), reused_groups=len(groups)-len(new_rows)))
    write_tsv(inputs / 'crc-pending-pairs.tsv', ['representative', 'pair', 'kind', 'body', 'log', 'log_sha256'], pending)
    source_logs = {row['log']: row['log_sha256'] for row in pending}
    assert len({(row['log'], row['log_sha256']) for row in pending}) == len(source_logs)
    assert all(sha(ROOT / path) == digest for path, digest in source_logs.items())
    sources['crc-pending-pairs.tsv'] = {
        'path': str((final / 'inputs/crc-pending-pairs.tsv').relative_to(ROOT)),
        'sha256': sha(inputs / 'crc-pending-pairs.tsv'),
        'generated_from': ['baseline-crc-pending-pairs.tsv', 'updated-crc.tsv',
                           'confluence-manifest.json'],
        'source_logs': [{'path': path, 'sha256': digest}
                        for path, digest in sorted(source_logs.items())]}
    dump(inputs / 'sources.json', sources)
    counts = collections.Counter(r['representative'] for r in pending)
    assert set(counts) == {j['representative'] for j in jobs if j['verdict'] == 'MAYBE'}
    dump(crc / 'critical-pair-counts.json', dict(counts=dict(jobs=len(counts), with_pending_pairs=len(counts), pairs=len(pending)),
         source='../inputs/crc-pending-pairs.tsv', source_sha256=sha(inputs / 'crc-pending-pairs.tsv'),
         jobs=[dict(representative=rep, members=len(groups[rep]), pending_pairs=n) for rep, n in sorted(counts.items())]))
    return dict(affected=len(affected), termination_remeasured=len(updates),
                crc_remeasured=len(new_rows), crc_groups=len(groups), crc_members=len(seen))

def main(out):
    assert not out.exists(), f'Refusing to overwrite snapshot: {out}'
    out.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(prefix=f'.{out.name}.', dir=out.parent) as temporary:
        stage = Path(temporary)
        summary = assemble(stage, out)
        assert not out.exists(), f'Refusing to overwrite snapshot: {out}'
        stage.rename(out)
    print(json.dumps(summary, indent=2))

if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--out', type=Path, default=ROOT / 'paper/data/evaluation-2026-12-15-builtin-rules')
    main(parser.parse_args().out.resolve())
