#!/usr/bin/env python3
"""Freeze completed measurements and assemble the paper's reporting snapshot.

Inputs are copied once into OUT/inputs and subsequently read from there, so
rebuilding is deterministic even while other experiments continue. Original
verdicts and source hashes are retained; only reporting tables use MEMORY_LIMIT.
No experiment or immutable historical snapshot is modified.
"""
import argparse
import collections
import csv
import hashlib
import json
from pathlib import Path

from capture_confluence import job_record
from classify_crc_maybe import pairs
from evaluation_results import merge_results, reported_verdict, MEMORY_LIMIT_BYTES
from evaluation_scope import SCOPE_PATH, excluded_symbols
from render_verification_figures import read_tsv, write_tsv, write_text

ROOT = Path(__file__).resolve().parents[2]
DEFAULT_OUT = ROOT / 'paper/data/evaluation-2026-12-15'
BASE = ROOT / 'paper/data/2026-12-06-134552'
COMPARE = ROOT / 'sweeps/remeasure-69145b19/comparison-672-a67b6f90'
OLD_CRC = ROOT / 'sweeps/confluence-direct-30m-20261210-155810'
NEW_CRC = ROOT / 'sweeps/confluence-matching-fix/confluence-direct-30m-20261213-extern-filtered'
REPAIRS = ROOT / 'sweeps/termination-32g-reruns/run-20261214-224926'
TOOLS = {'aprove', 'natt', 'nattpp', 'muterm', 'nti', 'mint'}


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def dump(path, obj):
    write_text(path, json.dumps(obj, indent=2, ensure_ascii=False) + '\n')


def main(out):
    out.mkdir(parents=True, exist_ok=True)
    inputs = out / 'inputs'
    inputs.mkdir(exist_ok=True)
    sources_path = inputs / 'sources.json'
    sources = json.loads(sources_path.read_text()) if sources_path.exists() else {}

    def capture(path, name):
        target = inputs / name
        if not target.exists():
            target.write_bytes(path.read_bytes())
            sources[name] = dict(path=str(path.relative_to(ROOT)), sha256=sha(target))
            dump(sources_path, sources)
        assert sha(target) == sources[name]['sha256'], name
        return target

    def table(path, name):
        return read_tsv(capture(path, name))

    definitions = table(BASE / 'definitions.tsv', 'original-definitions.tsv')
    original = table(BASE / 'termination.tsv', 'original-termination.tsv')
    updates = table(COMPARE / 'combined/results.tsv', 'updated-termination.tsv')
    changes = table(COMPARE / 'source/changeset/changeset.tsv', 'changeset.tsv')
    capture(COMPARE / 'provenance.json', 'update-provenance.json')
    capture(COMPARE / 'combined/comparison-summary.json', 'comparison-summary.json')
    repairs = table(REPAIRS / 'results.tsv', 'completed-repairs.tsv')
    capture(REPAIRS / 'STATUS.txt', 'repair-status.txt')
    capture(SCOPE_PATH, 'evaluation-scope.json')
    assert sha(inputs / 'evaluation-scope.json') == sha(SCOPE_PATH)
    old_meta = json.loads(capture(BASE / 'metadata.json', 'original-metadata.json').read_text())
    changes_by_symbol = {r['symbol']: r for r in changes}
    changed = {r['symbol'] for r in changes if r['trs_changed'] == '1'}
    assert len(changed) == 112
    assert {(r['symbol'], r['tool']) for r in updates} == {(s, t) for s in changed for t in TOOLS}
    assert len(updates) == 672
    assert not {r['symbol'] for r in repairs} & changed
    measured = merge_results(merge_results(original, updates), repairs)
    assert len(measured) == 6120
    for d in definitions:
        change = changes_by_symbol[d['symbol']]
        assert d['ctrs_rules'] == change['slice_rules_old']
        d['ctrs_rules'] = change['slice_rules_new']
    empty, extern = excluded_symbols(definitions)
    included = {d['symbol'] for d in definitions} - empty - extern
    assert len(included) == 868
    assert len(included & changed) == 15
    term = out / 'termination'
    term.mkdir(exist_ok=True)
    write_tsv(term / 'definitions.tsv', list(definitions[0]), definitions)
    write_tsv(term / 'raw-termination.tsv', list(measured[0]), measured)
    reported = [dict(r, verdict=reported_verdict(r), recorded_verdict=r['verdict']) for r in measured]
    write_tsv(term / 'termination.tsv', list(reported[0]), reported)
    term_meta = dict(
        cutoff=max(r['finished_at'] for r in measured), state='complete',
        recorded_rows=len(measured), planned_rows=len(definitions)*6,
        checker_limit_seconds=1800, memory_limit_bytes=MEMORY_LIMIT_BYTES,
        definitions_sha256=sha(term/'definitions.tsv'), results_sha256=sha(term/'termination.tsv'),
        raw_results_sha256=sha(term/'raw-termination.tsv'),
        spec_sha256=old_meta['spec_sha256'],
        provenance='../inputs/sources.json', translator_revision='69145b19',
        source_commit='a67b6f905aa099e7d6ab83468e01d17876413d31',
        changed_pairs=len(updates), in_scope_changed_pairs=15*6,
        completed_repair_pairs=len(repairs), pending_repair_pairs=14-len(repairs),
        natt_note='Part A: source build e007995e; original binary da1e2caa. All 67 verdicts agree.',
        reporting_rule='MEMORY_LIMIT for peak RSS >= 32 GiB or a recorded memory-monitor cancellation; raw verdicts retained.')
    dump(term/'metadata.json', term_meta)

    # Direct CRC: changed feeds supersede old checks; filter group members.
    feeds = {r['representative']: r for r in table(
        ROOT/'sweeps/confluence-matching-fix/feeddiff/feeds.tsv', 'feed-comparison.tsv')}
    old_groups = json.loads(capture(OLD_CRC/'groups.json', 'original-crc-groups.json').read_text())
    new_groups = json.loads(capture(NEW_CRC/'groups.json', 'corrected-crc-groups.json').read_text())
    old_rows = table(OLD_CRC/'results.tsv', 'original-crc-results.tsv')
    new_rows = table(NEW_CRC/'results.tsv', 'corrected-crc-results.tsv')
    new_config = json.loads(capture(NEW_CRC/'config.json', 'corrected-crc-config.json').read_text())
    new_progress = json.loads(capture(NEW_CRC/'progress.json', 'corrected-crc-progress.json').read_text())
    assert new_progress['state']=='complete' and len(new_rows)==390
    old_jobs = {r['representative']: r for r in table(
        ROOT/'sweeps/confluence-matching-fix/before-fix/confluence-2026-12-12-143439/jobs.tsv',
        'original-crc-jobs.tsv')}
    new_jobs_path = inputs/'corrected-crc-jobs.tsv'
    if not new_jobs_path.exists():
        index = {s:i for i,s in enumerate(new_config['symbols'])}
        checked = []
        for row in new_rows:
            rep = row['symbol']
            stats = job_record(NEW_CRC, index[rep], row, new_groups[rep])
            assert stats['normalized']=='-'
            checked.append(dict(representative=rep, normalized=stats['normalized'], chc=stats['chc']))
        write_tsv(new_jobs_path, list(checked[0]), checked)
        sources[new_jobs_path.name] = dict(path=str(NEW_CRC.relative_to(ROOT))+'/tools/mfe/jobs/*/result.json and CLI records', sha256=sha(new_jobs_path))
        dump(sources_path, sources)
    assert sha(new_jobs_path)==sources[new_jobs_path.name]['sha256']
    new_jobs = {r['representative']:r for r in read_tsv(new_jobs_path)}
    grouped = {}; crc_rows=[]; jobs=[]; counts=collections.Counter(); seen=set()
    by_symbol={d['symbol']:d for d in definitions}
    for source, rows, groups, details in [('original',old_rows,old_groups,old_jobs),('corrected',new_rows,new_groups,new_jobs)]:
        for r in rows:
            rep=r['symbol']
            if source=='original' and feeds[rep]['changed']!='no':continue
            members=[s for s in groups[rep] if s in included]
            if not members:continue
            assert rep in members and rep not in grouped and not seen.intersection(members)
            assert all(by_symbol[s]['ctrs_rules']==by_symbol[rep]['ctrs_rules'] for s in members)
            assert details[rep]['normalized']=='-'
            grouped[rep]=members;seen.update(members);counts[source]+=1
            verdict=reported_verdict(r)
            crc_rows.append(dict(r,verdict=verdict,recorded_verdict=r['verdict']))
            jobs.append(dict(representative=rep, kind=by_symbol[rep]['kind'],ctrs_rules=by_symbol[rep]['ctrs_rules'],
                members=len(members), verdict=verdict,normalized='-',chc=details[rep]['chc'],
                seconds=r['seconds'],wall_seconds=r['wall_seconds'],finished_at=r['finished_at']))
    assert dict(counts)=={'original':376,'corrected':390}
    assert seen==included and len(grouped)==766
    crc=out/'confluence';crc.mkdir(exist_ok=True)
    write_tsv(crc/'definitions.tsv',list(definitions[0]),[d for d in definitions if d['symbol'] in included])
    write_tsv(crc/'confluence.tsv',list(crc_rows[0]),crc_rows)
    write_tsv(crc/'jobs.tsv',list(jobs[0]),jobs)
    dump(crc/'groups.json',grouped)
    dump(crc/'metadata.json',dict(
        run=str(out.relative_to(ROOT)),cutoff=max(r['finished_at'] for r in crc_rows),
        state='complete',recorded_jobs=766,planned_jobs=766,recorded_definitions=868,definitions=868,
        checker_limit_seconds=1800,memory_limit_bytes=MEMORY_LIMIT_BYTES,
        termination_snapshot=str(term.relative_to(ROOT)),normalization_mode='direct',
        translator_revision='634eece0',provenance='../inputs/sources.json',
        definitions_sha256=sha(crc/'definitions.tsv'),results_sha256=sha(crc/'confluence.tsv'),
        groups_sha256=sha(crc/'groups.json'),jobs_sha256=sha(crc/'jobs.tsv')))
    # Archive the actual pending-pair text so the paper's count is reproducible
    # without the live sweep directories or the old run-specific classification.
    pending_path = inputs/'crc-pending-pairs.tsv'
    if not pending_path.exists():
        pending = []
        for job in jobs:
            if job['verdict'] != 'MAYBE':
                continue
            rep = job['representative']
            run = NEW_CRC if rep in new_groups else OLD_CRC
            config = json.loads((run/'config.json').read_text())
            index = config['symbols'].index(rep)
            result = json.loads((run/f'tools/mfe/jobs/{index:04d}/result.json').read_text())
            logs = list((run/result['attempt']/'proofs').glob('*/stdout.log'))
            assert len(logs) == 1
            found = list(pairs(logs[0].read_text()))
            assert found, rep
            for kind, name, body in found:
                pending.append(dict(representative=rep, pair=name, kind=kind,
                    body=body, log=str(logs[0].relative_to(ROOT)), log_sha256=sha(logs[0])))
        write_tsv(pending_path, list(pending[0]), pending)
        sources[pending_path.name] = dict(path='MFE pending-pair blocks from the selected direct CRC jobs', sha256=sha(pending_path))
        dump(sources_path, sources)
    assert sha(pending_path) == sources[pending_path.name]['sha256']
    pending = read_tsv(pending_path)
    pair_counts = collections.Counter(r['representative'] for r in pending)
    assert set(pair_counts) == {j['representative'] for j in jobs if j['verdict']=='MAYBE'}
    dump(crc/'critical-pair-counts.json', dict(
        counts=dict(jobs=len(pair_counts), with_pending_pairs=len(pair_counts), pairs=len(pending)),
        source='../inputs/crc-pending-pairs.tsv', source_sha256=sha(pending_path),
        jobs=[dict(representative=rep, members=len(grouped[rep]), pending_pairs=count)
              for rep,count in sorted(pair_counts.items())]))
    print(json.dumps(dict(termination_pairs=len(measured),replacements=len(updates),repairs=len(repairs),
        pending_repairs=14-len(repairs),confluence_checks=len(jobs),confluence_definitions=len(seen)),indent=2))


if __name__=='__main__':
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--out',type=Path,default=DEFAULT_OUT)
    main(parser.parse_args().out.resolve())
