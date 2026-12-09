#!/usr/bin/env python3
"""Offline verification of captured public PR evidence against local git objects."""
import collections
import datetime
import hashlib
import json
from pathlib import Path
import re
import subprocess

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[3]
KST = datetime.timezone(datetime.timedelta(hours=9))
BEFORE = '8b5bb4d5b965340b2e7b9b9ee3c749b2292ac586'
DECODE = '442054eeb388b11554173f4f23a9f43db15aa92f'
STRIP = '87ec9d376ae74dd23e4cc79ac8f407e92c16a768'
NATIVE = 'spectec/targets/p4/builtins/numerics.ml'
BUILTIN = 'spectec/lib/rewrite/translate/builtin.ml'
STDLIB = 'spectec/specs/p4/0-aux/0.0-stdlib.spectec'
WITNESSES = ROOT / 'sweeps/termination-pre-fix-20261208/witnesses'


def git(*args):
    return subprocess.check_output(['git', *args], cwd=ROOT)


def sha(raw):
    return hashlib.sha256(raw).hexdigest()


def blob(raw):
    return hashlib.sha1(b'blob ' + str(len(raw)).encode() + b'\0' + raw).hexdigest()


def read(name):
    return json.loads((HERE / name).read_text())


def function(text):
    match = re.search(r"let rec bitstr_to_int'.*?(?=\nlet bitstr_to_int )", text, re.S)
    assert match
    return re.sub(r'\s+', ' ', re.sub(r'\(\*.*?\*\)', '', match[0], flags=re.S)).strip()


def kst(value):
    return datetime.datetime.fromisoformat(value.replace('Z', '+00:00')).astimezone(KST).isoformat() if value else None


checks = {}
def check(name, condition):
    checks[name] = bool(condition)
    assert condition, name


for record in read('fetch-provenance.json'):
    check('captured_hash:' + Path(record['path']).name, sha((ROOT / record['path']).read_bytes()) == record['sha256'])

prs = {n: read(f'pr-{n}-metadata.json') for n in (287, 292, 293)}
files = {n: read(f'pr-{n}-files.json') for n in prs}
commits = {n: read(f'pr-{n}-commits.json') for n in prs}
check('local_decoder_direct_parent', git('rev-parse', DECODE + '^').decode().strip() == BEFORE)
check('local_strip_direct_parent', git('rev-parse', STRIP + '^').decode().strip() == DECODE)
check('pr287_merged', prs[287]['state'] == 'closed' and prs[287]['merged'] is True and prs[287]['merged_at'] is not None)
check('pr292_closed_unmerged', prs[292]['state'] == 'closed' and prs[292]['merged'] is False and prs[292]['merged_at'] is None)
check('pr293_open_unmerged', prs[293]['state'] == 'open' and prs[293]['merged'] is False and prs[293]['merged_at'] is None)
check('pr292_pr293_same_head', prs[292]['head']['sha'] == prs[293]['head']['sha'])
check('pr292_pr293_same_single_commit', len(commits[292]) == len(commits[293]) == 1 and commits[292][0]['sha'] == commits[293][0]['sha'])
projection = lambda items: [(x['filename'], x['sha'], x.get('patch')) for x in items]
check('pr292_pr293_all_six_file_patches_identical', len(files[292]) == len(files[293]) == 6 and projection(files[292]) == projection(files[293]))

decoder_evidence = {}
strip_evidence = {}
for phase, revision in [('before', BEFORE), ('after', DECODE)]:
    local = git('show', f'{revision}:{NATIVE}')
    remote = (HERE / f'pr-287-{phase}-numerics.ml').read_bytes()
    check(f'decoder_{phase}_function_equal_without_comments_and_whitespace', function(local.decode()) == function(remote.decode()))
    decoder_evidence[phase] = dict(local_commit=revision, local_path=NATIVE,
        local_file_sha256=sha(local), remote_file=f'pr-287-{phase}-numerics.ml', remote_file_sha256=sha(remote),
        normalized_function_sha256=sha(function(local.decode()).encode()))
for phase, revision in [('before', DECODE), ('after', STRIP)]:
    local = git('show', f'{revision}:{STDLIB}')
    remote = (HERE / f'pr-292-{phase}-0.0-stdlib.watsup').read_bytes()
    check(f'strip_{phase}_entire_file_byte_identical', local == remote)
    strip_evidence[phase] = dict(local_commit=revision, local_path=STDLIB,
        remote_file=f'pr-292-{phase}-0.0-stdlib.watsup', sha256=sha(local), git_blob_sha1=blob(local))
check('candidate_and_decoder_fix_stdlib_identical', git('show', f'{BEFORE}:{STDLIB}') == git('show', f'{DECODE}:{STDLIB}'))
for label, left, right in [('decoder', BEFORE, DECODE), ('strip', DECODE, STRIP)]:
    (HERE / f'local-{label}.diff').write_bytes(git('diff', left, right))
decoder_paths = git('diff', '--name-only', BEFORE, DECODE).decode().splitlines()
check('decoder_local_change_only_native_and_analysis_builtin', sorted(decoder_paths) == sorted([NATIVE, BUILTIN]))
check('strip_local_change_only_stdlib', git('diff', '--name-only', DECODE, STRIP).decode().splitlines() == [STDLIB])
upstream_operations = next(x for x in files[287] if x['filename'] == 'spec/3-operations/3-operations.watsup')
check('pr287_separate_unsigned_negation_fix', '+  -- if i\' = $int_to_bitstr(w, $($pow2(w) - i))' in upstream_operations['patch'])
local_builtin_patch = git('diff', BEFORE, DECODE, '--', BUILTIN).decode()
check('analysis_builtin_has_positive_guard', '+          (T.lt_int_t (T.int_lit ~scalars 0) w, T.bool_t ~scalars true);' in local_builtin_patch)
check('analysis_builtin_has_nonpositive_base', '+          [ (T.leq_int_t w (T.int_lit ~scalars 0), T.bool_t ~scalars true) ];' in local_builtin_patch)

embedded_path = WITNESSES / 'full-input-cycle-embeddings.json'
embedded = json.loads(embedded_path.read_text())
counts = dict(collections.Counter(x['head'] for x in embedded['results']))
check('existing_embedding_count_152_plus_1_plus_1', counts == dict(bitstr_to_int=152, strip_prefix_rec=1, strip_suffix_rec=1))
check('existing_embeddings_all_verified', all(x['result'] == 'verified_nonempty_ground_cycle' for x in embedded['results']))
linkage = {}
for symbol, reports, fix, count in [('bitstr_to_int', [287], DECODE, 152), ('strip_prefix_rec', [292,293], STRIP, 1), ('strip_suffix_rec', [292,293], STRIP, 1)]:
    records = {}
    for phase in ('before', 'after'):
        path = WITNESSES / f'{symbol}-{phase}-trs-replay.json'
        value = json.loads(path.read_text())
        records[phase] = dict(path=str(path.relative_to(ROOT)), sha256=sha(path.read_bytes()),
            result=value['result'], steps=value['steps'], start=value['start'], target=value['target'], limitation=value.get('limitation'))
    linkage[symbol] = dict(pr_numbers=reports, local_fix=fix, embedding_count=count, existing_replay_evidence=records)

summary_prs = {}
for number, value in prs.items():
    summary_prs[str(number)] = {key: value[key] for key in ('html_url','state','merged','merge_commit_sha')}
    summary_prs[str(number)].update(head=value['head']['sha'], commit_parent=commits[number][0]['parents'][0]['sha'],
        created_at_kst=kst(value['created_at']), merged_at_kst=kst(value['merged_at']))
    original = json.loads((HERE.parent / f'pr-{number}.json').read_text())
    check(f'pr{number}_initial_and_fresh_identity_status_match', all(original[k] == value[k] for k in ('state','merged','merged_at','merge_commit_sha')) and original['head']['sha'] == value['head']['sha'])

report = dict(verified_at_kst=datetime.datetime.now(KST).isoformat(), checks=checks, all_checks_passed=all(checks.values()),
    local_chain=[BEFORE,DECODE,STRIP], pull_requests=summary_prs, decoder_function_comparison=decoder_evidence,
    strip_file_comparison=strip_evidence, witness_linkage=linkage,
    existing_embedding_artifact=dict(path=str(embedded_path.relative_to(ROOT)), sha256=sha(embedded_path.read_bytes()), counts=counts, scope=embedded['scope']),
    counting=dict(termination_defect_families=2, affected_helpers=3, verified_exported_trs_slices=154,
        excluded='PR 287 unsigned negation range/wrapping bug is functional correctness, not counted as a termination defect.',
        duplicate_reports='PRs 292 and 293 carry the same commit and patches; not independent defects.'),
    exact_first_discovery_commit=None,
    limitations=['Candidate 8b5bb4d5 predates the two local fixes, but postdates public PR 287 and its upstream merge.',
        'A local repair commit or PR creation timestamp does not establish the exact first-discovery commit.',
        '154 exported TRS slices containing verified cycles do not establish source-level reachability from every root or 154 independent bugs.',
        'This audit reads existing witness artifacts; it does not rerun solvers or interpreters.',
        'Fixed strip TRS target replay is not_found due to the documented historical isStuckHead analysis fallback limitation; native full-spec interpreter repair is separately observed.',
        'Upstream PR 292 reports three suffix call sites in its own revision; local 8b5 has no nonrecursive caller of either _rec helper. Do not transfer upstream reachability claims to the local snapshot.'])
(HERE / 'verification.json').write_text(json.dumps(report,ensure_ascii=False,indent=2)+'\n')
print(json.dumps(dict(all_checks_passed=report['all_checks_passed'],checks=len(checks),embedding_counts=counts,output=str(HERE/'verification.json')),ensure_ascii=False))
