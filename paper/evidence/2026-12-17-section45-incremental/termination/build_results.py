"""Reconcile the targeted source-termination preservation audit without rerunning witnesses."""
import json, csv, pathlib, hashlib, collections, subprocess
P = pathlib.Path
OUT = P(__file__).resolve().parent
OLD = P('paper/evidence/2026-12-14-source-termination-audit')
LATEST = P('paper/data/evaluation-2026-12-15-builtin-rules')
FROZEN = P('sweeps/builtin-rules-20261215/postpatch/source')
MEASURED = P('sweeps/builtin-rules-20261215/termination/spec')
def sha(p): return hashlib.sha256(P(p).read_bytes()).hexdigest()
def table(p): return list(csv.DictReader(open(p), delimiter='\t'))
affected_path = P('sweeps/builtin-rules-20261215/postpatch/affected-definitions.tsv')
affected = table(affected_path)
prior = {r[0]: r for r in list(csv.reader(open(OLD/'results.tsv'), delimiter='\t'))[1:]}
sourcemap = {r['symbol']: r for r in json.loads((OLD/'source-map.json').read_text())}
scopepath = P('sweeps/builtin-rules-20261215/postpatch/scope.json')
defpath = LATEST/'termination/definitions.tsv'
excluded = set(json.loads(scopepath.read_text())['excluded_extern_definitions'])
empty = {r['symbol'] for r in table(defpath) if int(r['ctrs_rules']) == 0}
vs = collections.defaultdict(set)
for r in table(LATEST/'termination/termination.tsv'):
    if r['symbol'] not in excluded | empty: vs[r['symbol']].add(r['verdict'])
best = {s: 'YES' if 'YES' in v else 'MAYBE' for s, v in vs.items() if 'YES' in v or 'MAYBE' in v}
assert len(vs) == 868 and set(best) == set(prior)
assert len(affected) == 72 and len({r['symbol'] for r in affected}) == 72
changed_best = [{'symbol': s, 'old': prior[s][1], 'new': v} for s,v in sorted(best.items()) if prior[s][1] != v]
assert changed_best == [{'symbol': '$write_bits_from_value', 'old': 'YES', 'new': 'MAYBE'}]
groups = {
'alias-or-opaque-encoding-only': {
 'analysis_kind': 'preservation', 'judgment': 'TRUE',
 'reason': 'Alias forwarders and reified opaque constructors add checker reductions. Source rules and finite lookup/list/cursor/type-tree measures are unchanged. Opaque compare/hash and existing eBPF state operations retain the same bodies. Var_init and EBPF_init_globals require supported concrete types for successful output; unsupported forms or failed premises end finitely and do not narrow the declared-type termination domain.'},
'existing-bit-replacement': {
 'analysis_kind': 'preservation', 'judgment': 'TRUE',
 'reason': 'Existing bitacc_replace body is unchanged; the delta adds checker rules. Guards reject negative/reversed indices; pow2 and shifts run finitely on finite integers; unrepresentable host indices raise finite exceptions. Lvalue operations descend the storage-reference spine; copyout consumes list tails; both bitacc wrappers make one builtin call.'},
'constructor-cycle-preserved': {
 'analysis_kind': 'preservation', 'judgment': 'FALSE',
 'reason': 'All 34 previously hashed interpreter sources and all 103 specification files match frozen measured sources. Witness wrappers still reach the same control-constructor cycle. New builtins do not occur in that cycle; packet wrapper setup uses unchanged init_objectState packet initialization. Global constructor and store remain invariant; only PATH grows. Object-kind checks and store insertion after recursive return remain unreachable. Reuse prior runs and source invariant without new executions.'},
'new-finite-sort': {
 'analysis_kind': 'source-contract-reanalysis', 'judgment': 'TRUE',
 'reason': 'New sort_ decodes a finite list and stable-sorts it using terminating Bigint.compare; it does not call the source interpreter or select_action. select_action has no recursive clause; its CUSTOMS scan and reverse are finite. Stability affects tie results, not termination.'},
'new-capped-conversions': {
 'analysis_kind': 'source-contract-reanalysis', 'judgment': 'TRUE',
 'reason': 'Source function traverses strict value children. For declared natural widths 0..2048 each new conversion executes List.init width, finite shifts and optional finite masking. Width zero returns empty; widths >2048 return an error before machine-integer conversion/allocation. Negative widths are outside the declared natural domain. Finite errors do not assert successful evaluation.'},
'existing-finite-bit-folds': {
 'analysis_kind': 'preservation', 'judgment': 'TRUE',
 'reason': 'Existing bits_to_int_unsigned folds over a finite bool list; signed conversion uses that fold and pow2 of its finite length, or errors on an empty list. Neither body changed. New checker rules leave this premise intact; mutual value/field writers still decrease strict value children or list tails.'}}
rows = []
for a in affected:
    s, b = a['symbol'], a['reachable_added_builtins']
    row = prior[s]
    g = ('constructor-cycle-preserved' if row[2] == 'FALSE' else 'new-finite-sort' if b == 'sort_' else 'new-capped-conversions' if 'int_to_bits_' in b else 'existing-finite-bit-folds' if 'bits_to_int_' in b else 'existing-bit-replacement' if b == 'bitacc_replace' else 'alias-or-opaque-encoding-only')
    m = sourcemap[s]; op = P(m['source']['path'])
    mp = MEASURED/op.relative_to('sweeps/remeasure-69145b19/spec-69145b19')
    assert sha(mp) == sha(op)
    rows.append({'definition': s, 'verdict': row[2], 'reason': groups[g]['reason'], 'kind': a['kind'], 'old_best': row[1], 'latest_best': best[s], 'old_judgment': row[2], 'group': g, 'analysis_kind': groups[g]['analysis_kind'], 'source': {'path': str(mp), 'line': m['source']['line'], 'sha256': sha(mp), 'source_symbol': m['source_symbol']}, 'prior_basis': row[3], 'reachable_new_checker_builtin_rules': b.split(',') if b else [], 'reachable_alias_forwarders': a['reachable_alias_forwarders'].split(',') if a['reachable_alias_forwarders'] else []})
for g,d in groups.items():
    d['definitions'] = [r['definition'] for r in rows if r['group'] == g]
    d['count'] = len(d['definitions'])
prov = json.loads((OLD/'runtime/provenance.json').read_text())
checks = {}
for label, items in [('specifications', prov['spec_files']), ('runtime_interpreter_sources', prov['interpreter_sources'])]:
    records = []
    for path,h in items.items():
        q = MEASURED/P(path).relative_to('sweeps/remeasure-69145b19/spec-69145b19') if label == 'specifications' else FROZEN/path
        got = sha(q); assert got == h, str(q)
        records.append({'old_path': path, 'frozen_measured_path': str(q), 'old_sha256': h, 'frozen_sha256': got, 'equal': True})
    checks[label] = {'checked': len(records), 'all_equal': True, 'records': records}
postmanifest = P('sweeps/builtin-rules-20261215/postpatch/manifest.json')
post = json.loads(postmanifest.read_text()); postidx = {x['path']: x['sha256'] for x in post['files']}
termanifest = LATEST/'inputs/termination-manifest.json'
tm = json.loads(termanifest.read_text())
assert sha(postmanifest) == tm['postpatch_manifest_sha256']
manifest_checks = []
paths = [r['frozen_measured_path'] for r in checks['runtime_interpreter_sources']['records']]
paths += [str(FROZEN/p) for p in ['spectec/lib/lang/il/opaque.ml', 'spectec/lib/rewrite/translate/to_ctrs.ml', 'spectec/lib/rewrite/translate/builtin.ml', 'spectec/lib/rewrite/translate/builtin_numbers.ml', 'spectec/lib/rewrite/translate/builtin_text_sort.ml', 'spectec/lib/rewrite/translate/builtin_ebpf.ml', 'spectec/lib/rewrite/maude/builtin_native_numbers.ml', 'spectec/lib/rewrite/maude/to_maude.ml', 'spectec/targets/p4/builtins/ints.ml', 'spectec/targets/p4/builtins/numerics.ml', 'spectec/targets/p4/builtins/lists.ml', 'spectec/targets/p4/builtins/texts.ml', 'spectec/targets/p4/builtins/ebpf.ml', 'spectec/targets/p4/builtins/packet_in.ml']]
for path in paths:
    got = sha(path); assert got == postidx[path], path
    current = str(P(path).relative_to(FROZEN)); assert sha(current) == got, current
    manifest_checks.append({'frozen_path': path, 'sha256': got, 'matches_manifest': True, 'current_path': current, 'current_equals_frozen': True})
checks['cited_implementation_files'] = {'checked': len(manifest_checks), 'all_match_postpatch_manifest': True, 'current_equals_frozen': True, 'records': manifest_checks}
specidx = {x['path']: x['sha256'] for x in tm['files']}
for r in checks['specifications']['records']: assert specidx[r['frozen_measured_path']] == r['frozen_sha256']
checks['measured_specification_manifest'] = {'checked': 103, 'all_match': True}
body_checks = []
for path,start,end,newend in [
    ('spectec/targets/p4/builtins/numerics.ml', "let rec shl'", 'let builtins', '(* The pinned later-upstream contract'),
    ('spectec/targets/p4/builtins/ebpf.ml', 'let init_object_state', 'let packet_in_state', 'let packet_in_state'),
    ('spectec/lib/lang/il/opaque.ml', 'let compare ', None, None)]:
    base = subprocess.check_output(['git', 'show', post['head']+':'+path], text=True)
    measured_body = (FROZEN/path).read_text()
    oldpart = base[base.index(start):base.index(end) if end else len(base)].strip()
    newpart = measured_body[measured_body.index(start):measured_body.index(newend) if newend else len(measured_body)].strip()
    assert oldpart == newpart, path
    body_checks.append({'path':path, 'baseline_commit':post['head'], 'start_marker':start, 'baseline_end_marker':end, 'measured_end_marker':newend, 'body_sha256_after_outer_whitespace_strip':hashlib.sha256(oldpart.encode()).hexdigest(), 'equal':True})
checks['existing_runtime_body_comparisons'] = body_checks

refs = [OLD/'results.tsv', OLD/'source-map.json', OLD/'provenance-check.json', OLD/'runtime/provenance.json', OLD/'runtime/verification.json', OLD/'runtime/review.md', OLD/'runtime/inputs/all-witnesses.spectec', OLD/'runtime/inputs/core-witnesses.spectec', OLD/'runtime/results.tsv', OLD/'batches/review-dependencies/review.md', postmanifest, termanifest, LATEST/'termination/termination.tsv', scopepath, defpath, affected_path]
res = {
'audit_date': '2026-12-17',
'task': 'Incremental source-termination impact review for section 4.5',
'scope': '72 changed generated inputs: 70 preservation checks and 2 source-contract reanalyses, not a rerun of the complete prior audit',
'semantic_domain': 'All finite ground inputs satisfying declared SpecTec relation/function types. Matching premises and supported concrete forms are conditions for successful results, not extra exclusions from this domain; failed premises, unsupported cases and runtime errors count as finite termination. FALSE denotes raw relation-input nontermination, not a whole-program P4 bug label. TRUE excludes divergent recursion and does not promise successful evaluation on every input.',
'population_check': {'measured_scope': len(vs), 'prior_audited': len(prior), 'latest_yes_or_maybe': len(best), 'equal_audited_symbols': True, 'changed_best': changed_best, 'affected': len(rows), 'affected_kinds': dict(collections.Counter(r['kind'] for r in rows)), 'affected_retained': dict(collections.Counter(r['verdict'] for r in rows)), 'analysis_kinds': dict(collections.Counter(r['analysis_kind'] for r in rows)), 'affected_judgment_changes': [], 'inherited_prior_total': dict(collections.Counter(v[2] for v in prior.values())), 'latest_best_counts': dict(collections.Counter(best.values()))},
'new_runtime_executions': 0,
'prior_runtime_evidence_reused': {'individual_runs': 68, 'relations': 34, 'modes': ['IL', 'SL'], 'basis': 'Unchanged source-rule witness premises and 34 unchanged hashed interpreter sources; finite traces alone do not prove infinity.', 'limitation': 'No claim of fresh execution under the patched binary.'},
'groups': groups,
'new_interpreter_builtin_finiteness': {'sum_int': 'List.fold_left consumes finite input list.', 'min_int': 'Empty returns zero, otherwise List.fold_left consumes tail.', 'split_text': 'Finite String.split_on_char and List.map; separator length other than one returns error.', 'sort_': 'Finite decoding/maps and stable_sort with Bigint.compare.', 'int_to_bits_unsigned': 'Natural width 0..2048 gives exactly width List.init iterations; larger width returns error.', 'int_to_bits_signed': 'Same width bound plus finite bit mask and shifts.'},
'negative_width_boundary': {'declared_domain': 'nat excludes negative payloads', 'value_typecheck_reference': 'spectec/lib/interp/value_typecheck/value_typecheck.ml:18', 'arg_nat_reference': 'spectec/lib/interp/builtins/arg.ml:33', 'distinction': 'Arg.nat checks the Nat tag, not sign. Value_typecheck checks n>=0. Forged negative Nat payloads lie outside the audited domain; negative List.init or integer-conversion exceptions are finite failure, not a demonstrated divergent path.'},
'checker_vs_source': 'Alias forwarders, reified opaque state, builtin rule additions and native delegations affect generated analysis, not recursive source clauses. The write_bits_from_value YES->MAYBE is a checker abstention after exposing conversions; its finite source measure remains valid.',
'verification': checks,
'input_sha256': {str(p): sha(p) for p in refs},
'results': rows}
(OUT/'results.json').write_text(json.dumps(res, indent=2, ensure_ascii=False)+'\n')
print(json.dumps(res['population_check'], indent=2))
print('Verified cited frozen implementation files:', len(manifest_checks))
