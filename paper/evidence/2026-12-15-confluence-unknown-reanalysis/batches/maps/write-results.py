#!/usr/bin/env python3
"""Materialize the source-first maps audit; reads, but never edits, prior evidence."""
from pathlib import Path
import json

ROOT = Path(__file__).resolve().parents[5]
HERE = Path(__file__).resolve().parent
BASE = ROOT / 'paper/evidence/2026-12-15-confluence-unknown-reanalysis'
ASSIGN = json.loads((BASE / 'assignments/maps.json').read_text())
OLD = {x['representative']: x for x in json.loads((ROOT / 'paper/evidence/2026-12-15-confluence-audit/group-results.json').read_text())}

# Each statement below is a full-domain, source-clause argument, not an empirical
# extrapolation from the duplicate-key runtime observation or the CTRS verdict.
P = {
'$add_callableDef_non_overload_i': ('GLOBAL and BLOCK heads are disjoint. The callable identifier has one name projection; dom_map projects the fixed raw callable pair list, so its absence test has one Boolean. If true, add_map uniquely inserts; if false no clause succeeds. There is no recursive call.', ['dom_map','in_set','add_map']),
'$add_callableDef_non_overload_t': ('GLOBAL and BLOCK heads are disjoint. The name projection and raw-domain absence test have one result, then add_map and one record update fix the context. A failed test has no second branch.', ['dom_map','in_set','add_map']),
'$add_callableDef_overload_i': ('GLOBAL and BLOCK heads are disjoint. The raw-domain nonmembership premise deterministically permits or rejects the selected clause; add_map and the selected record-field replacement are unique.', ['dom_map','in_set','add_map']),
'$add_callableDef_overload_t': ('GLOBAL and BLOCK heads are disjoint. The selected environment, raw-domain nonmembership test, add_map insertion and record replacement are each single-valued; a failed premise leaves one stuck call.', ['dom_map','in_set','add_map']),
'$add_constructorDef_i': ('The sole clause selects GLOBAL.CONSTRUCTOR, applies add_map once, and replaces exactly that record field. On every finite raw constructor map, even with repeated keys, that insertion has one canonical result.', ['add_map']),
'$add_constructorDef_non_overload_t': ('The sole constructor clause projects the name from its callable identifier, tests membership in the raw constructor-key sequence, and inserts only when absent. Both the guard and add_map output are unique.', ['dom_map','in_set','add_map']),
'$add_constructorDef_t': ('The sole constructor clause checks the raw key-domain absence and conditionally performs one add_map insertion into GLOBAL.CONSTRUCTOR. Failure stops; success fixes one context.', ['dom_map','in_set','add_map']),
'$add_constructorDefs_i': ('The empty/empty and cons/cons heads are disjoint. Induction on the paired finite lists: the head add_constructorDef_i has one result, and the strictly shorter tail call has one result. Unequal lengths reach only a stuck residual.', ['$add_constructorDef_i','add_map']),
'$add_constructorDefs_t': ('The empty/empty and cons/cons heads are disjoint. Induction on the aligned finite input lists composes a unique add_constructorDef_t result with the unique shorter tail result. Unequal lists stop at a single stuck call.', ['$add_constructorDef_t','dom_map','in_set','add_map']),
'$add_object_e': ('One clause selects ARCH.STORE, performs the unique add_map operation for the fixed finite raw store, and replaces only STORE. Duplicate raw keys are canonically collapsed by the builtin in one way.', ['add_map']),
'$add_parserState_i': ('Its sole clause projects the raw BLOCK.STATE key sequence and checks name absence. If absent it inserts by add_map and changes one field; otherwise it cannot derive. No alternative source clause exists.', ['dom_map','in_set','add_map']),
'$add_store': ('The single clause delegates to add_map. On a fixed finite raw store, its map conversion, insertion, and sorted rendering are each deterministic, including repeated object IDs.', ['add_map']),
'$add_typeDef_i': ('Its sole GLOBAL clause inserts the type definition by add_map and replaces one context field. The fixed raw input map converts to one finite VMap regardless of duplicate keys.', ['add_map']),
'$add_typeDef_t': ('GLOBAL, BLOCK and LOCAL cursor heads are disjoint. The selected raw type-map domain yields one nonmembership Boolean; if true, add_map and the field replacement have one result, and if false no clause succeeds.', ['dom_map','in_set','add_map']),
'$add_typeDefs_t': ('Empty/empty returns the input. Cons/cons uses one add_typeDef_t outcome followed by a strictly shorter aligned-tail call, establishing uniqueness by induction. Unequal lengths have a single stuck residual.', ['$add_typeDef_t','dom_map','in_set','add_map']),
'$add_type_i': ('BLOCK and LOCAL cursor heads are disjoint. The chosen type map is inserted into by one add_map call and replaces only its corresponding field. GLOBAL has no successful clause.', ['add_map']),
'$add_types_i': ('Empty/empty returns IC. Cons/cons first computes one add_type_i result and recurses on shorter aligned tails, so induction gives one normal form; mismatched lengths remain stuck without a competing path.', ['$add_type_i','add_map']),
'$add_var_e': ('GLOBAL qualified and bare heads write the same global field, but their prefix constructors are disjoint. BLOCK and LOCAL heads are distinct; LOCAL requires a uniquely decomposed nonempty frame stack. Each selected add_map result is unique.', ['add_map']),
'$add_var_i': ('GLOBAL, BLOCK and LOCAL cursor heads are disjoint. The LOCAL frame stack has a unique head/tail split when nonempty. The raw-domain absence guard and add_map insertion are single-valued; a duplicate key makes the guard false.', ['dom_map','in_set','add_map']),
'$add_vars_e': ('Empty/empty returns EC; cons/cons computes one add_var_e result, then recurses on strictly shorter aligned tails. Induction gives one result, while a length mismatch yields one stuck residual.', ['$add_var_e','add_map']),
'$add_vars_i': ('Empty/empty returns IC; cons/cons computes one guarded add_var_i result and recurses on strictly shorter aligned tails. Any failed guard or unequal lengths leaves only a stuck residual, not a divergent result.', ['$add_var_i','dom_map','in_set','add_map']),
'$extend_map_typeId_typeIR': ('The sole generic instance uniquely decomposes both raw pair lists, extracts aligned key and value lists from the right map, then calls adds_map. Its fold has one result even when either input contains duplicate keys, and length mismatch is impossible because both extracted lists come from the same pair sequence.', ['adds_map']),
'$find_objectState_e': ('The ordinary clause uses the unique find_object_e option and a fixed EXTERN pattern to project the state. The otherwise clause is eligible only if that ordinary derivation fails. Its eps result therefore cannot compete with a state result; all premises normalize uniquely.', ['$find_object_e','find_map','otherwise']),
'$find_object_e': ('The sole clause calls find_map on ARCH.STORE. Arg.map folds the fixed raw pair sequence with last duplicate key winning; find_opt then fixes one option, present or absent.', ['find_map']),
'$find_object_qualified_e': ('The sole wrapper calls find_object_e with unchanged arguments. Its dependency has a unique normal form, including absent lookup and raw duplicate-key stores.', ['$find_object_e','find_map']),
'$find_parserState_e': ('The sole clause reads BLOCK.STATE with find_map. The fixed raw pair list is converted with last-key-wins semantics and yields exactly one option.', ['find_map']),
'$find_store': ('Its only clause succeeds when the unique find_map option is present and binds that object; absent lookup leaves only a stuck call. Duplicate raw object IDs are settled by the last-wins conversion.', ['find_map']),
'$find_typeDef_e': ('Bare and dotted prefixed-name constructors are disjoint; both use one global find_map lookup. A fixed raw map and name yield exactly one option after conversion.', ['find_map']),
'$find_typeDef_i': ('Bare and dotted name constructors are disjoint and each delegates to the same global find_map. The lookup normalizes to one option for every fixed raw map.', ['find_map']),
'$find_typeDef_t': ('Dotted names use GLOBAL; bare names choose GLOBAL, BLOCK or LOCAL by cursor. At each nearer layer, the present-option clause and absent-option fallback test the same unique find_map or find_maps result and cannot both succeed. Fallback strictly descends LOCAL to BLOCK to GLOBAL; all paths normalize uniquely, including missing values.', ['find_map','find_maps','otherwise']),
'$find_type_e': ('BLOCK directly returns one find_map option. For LOCAL, a present local lookup and the eps-triggered BLOCK fallback are exclusive because the same lookup has one result. GLOBAL has no clause; a missing local lookup recursively normalizes once at BLOCK.', ['find_map']),
'$find_var_e': ('Qualified names use GLOBAL; bare cursor heads partition GLOBAL, BLOCK and LOCAL. A BLOCK or LOCAL hit and its eps fallback inspect the same deterministic find_map/find_maps option, so only one can derive. Fallback decreases the layer depth, and an absent terminal lookup leaves one stuck residual.', ['find_map','find_maps']),
'$find_var_i': ('Qualified names use GLOBAL; bare cursor heads partition GLOBAL, BLOCK and LOCAL. BLOCK and LOCAL hit/fallback clauses test one unique optional lookup; present and eps cannot coincide. Recursive fallback shortens LOCAL to BLOCK to GLOBAL, and missing terminal values are uniquely stuck.', ['find_map','find_maps']),
'$find_var_t': ('Qualified GLOBAL and bare cursor heads are disjoint. At BLOCK and LOCAL, hit and fallback premises use the same unique optional lookup, so only one branch succeeds. Recursive fallback decreases layer depth, ending in one global option; an absent value cannot create a second result.', ['find_map','find_maps']),
'$find_var_value_t': ('The sole clause calls the uniquely normalizing find_var_t and matches the embedded value field of one present varTypeIR. Absent lookup or a nonmatching varTypeIR leaves only a stuck call; a successful projection is uniquely determined.', ['$find_var_t','find_map','find_maps']),
'$merge_frames': ('The only clause decomposes the second raw frame into one ordered pair sequence and extracts aligned key/value lists. adds_map folds them in that order over the first raw frame, so duplicates are settled deterministically and length mismatch cannot arise.', ['adds_map']),
'$update_objectState_e': ('The ordinary clause performs one find_object_e lookup, matches one EXTERN form, rebuilds that object with the supplied state, and performs one add_object_e insertion. Otherwise returns eps only when that entire derivation fails. Thus success and fallback cannot disagree, and each premise/RHS helper has one normal form.', ['$find_object_e','$add_object_e','find_map','add_map','otherwise']),
'$update_object_unqualified_e': ('There is one source clause. The raw store pair sequence has one decomposition; objectId_ends_with has a unique true/otherwise result for each key; ite and filter recursively traverse fixed finite lists with complementary Boolean heads. Their selected objectId_found pattern either matches uniquely or fails, and a successful add_object_e has one result. Zero or multiple suffix hits may make the premise stuck, but no second reduction result arises.', ['$objectId_ends_with','$filter_','$ite','$add_object_e','add_map']),
'$update_var_e': ('The qualified head updates GLOBAL uniquely. Bare GLOBAL membership either allows one update or blocks. Bare BLOCK update and fallback have complementary membership tests. Bare LOCAL has disjoint empty-stack, present-head, and absent-head cases; absent-head recursion strictly shortens the frame stack, then possibly falls to BLOCK and GLOBAL. Raw-domain guards and each update_map call are deterministic, so stuck and successful branches cannot diverge.', ['dom_map','in_set','update_map']),
}

assert len(P) == 39, len(P)
out = []
for a in ASSIGN:
    rep = a['representative']
    assert rep in P and rep in OLD
    detail, deps = P[rep]
    src = a['source_maps'][rep]['source']
    source_ref = f"{src['path']}:{src['line']}"
    old = OLD[rep]
    reason = 'The prior UNKNOWN retained the raw-map unique-key/normalization gap. This proof uses the original interpreter\'s explicit VMap.of_list conversion on every finite typed raw pair list, including duplicate keys, and analyzes all source clauses and recursively reduced helpers.'
    if rep == '$update_object_unqualified_e':
        reason = 'The prior UNKNOWN also required a unique suffix-selected object ID. The rule does not need that as a precondition for confluence: filtering is deterministic and its subsequent pattern either matches uniquely or fails. The original map conversion discharges the separate raw-map gap.'
    out.append({
        'representative': rep,
        'members': [m['symbol'] for m in a['members']],
        'verdict': 'TRUE',
        'scope': 'Original source-call reductions on finite ground values of the declared input types, including premise and RHS helper reductions; no unique-key assumption.',
        'proof': detail + ' The common map-normalization and terminating-helper argument in evidence.md applies to the whole declared ground domain, not merely the observed examples.',
        'remaining_obligations': [],
        'source_refs': [source_ref, 'sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:220', 'spectec/lib/interp/builtins/arg.ml:100', 'spectec/targets/p4/builtins/maps.ml:11', 'spectec/lib/interp/eval_il/interp.ml:340'],
        'dependencies': deps,
        'evidence': 'batches/maps/evidence.md',
        'counterexample': None,
        'old_reason_comparison': reason,
        'old_verdict': old['verdict'],
    })
assert len(out) == 39 and len({x['representative'] for x in out}) == 39
(HERE / 'results.json').write_text(json.dumps(out, indent=2, ensure_ascii=False) + '\n')
print('wrote', len(out), 'results')
