#!/usr/bin/env python3
"""Independent trace validation. Only writes this review directory; runs no solver/build/interpreter."""
import collections, datetime, hashlib, json, os, sys, time
from pathlib import Path
import independent_trs as t
OUT=Path(__file__).resolve().parent
DOC=OUT.parent
CANDIDATE=DOC/"inst-range-offset-candidate"
REPO=DOC.parents[2]
BASE=REPO/"sweeps/termination-pre-fix-20261208"
ARCHIVE=BASE/"candidate-8b5bb4d5/spectec"
EXPECTED_MANIFEST="ebf43d0e4207a5212ac51cb1bfd087f40f4becb52d87e16d27331fa7373136d7"
read_hashes={}
def sha(path):return hashlib.sha256(path.read_bytes()).hexdigest()
def read_text(path):
    path=path.resolve();raw=path.read_bytes();digest=hashlib.sha256(raw).hexdigest()
    if str(path) in read_hashes:assert read_hashes[str(path)]==digest
    read_hashes[str(path)]=digest
    return raw.decode()
def unique_object(pairs):
    out={}
    for key,value in pairs:
        if key in out:raise ValueError("duplicate JSON key "+key)
        out[key]=value
    return out
def read_json(path):return json.loads(read_text(path),object_pairs_hook=unique_object)
def write(name,value):(OUT/name).write_text(json.dumps(value,ensure_ascii=False,indent=2)+"\n")
begin=time.monotonic()
assert sorted(os.sched_getaffinity(0))==[14,15,30,31]
manifest=read_json(BASE/"manifest.json")
assert sha(BASE/"manifest.json")==EXPECTED_MANIFEST
pins={}
for item in manifest["files"]:
    path=str(Path(item["path"]).resolve())
    if path in pins:assert pins[path]==item["sha256"]
    pins[path]=item["sha256"]
def pinned(path):
    value=read_text(path);assert read_hashes[str(path.resolve())]==pins[str(path.resolve())]
    return value
inputs=json.loads(pinned(BASE/"inputs.json"))
input_record=inputs["Expr_inst"]["files"]["aprove"]
trs=Path(input_record["path"])
raw=pinned(trs);assert sha(trs)==input_record["sha256"]
variables,rules,line_numbers=t.load_rules(raw)
assert len(rules)==6202
# Freeze the exact source and implementation evidence used by the manual derivation.
source_ranges={
    "specs/p4/7-instantiation/7.03-inst-relation.spectec": [(5,10)],
    "specs/p4/7-instantiation/7.04-inst-expression.spectec": [(22,23),(245,262)],
    "specs/p4/7-instantiation/7.02-inst-context.spectec": [(7,35),(43,64)],
    "specs/p4/7-instantiation/7.01.2-dynamic-store.spectec": [(7,14)],
    "specs/p4/4-p4-ir/4.0-ir-syntax.spectec": [(136,145),(176,197)],
    "specs/p4/2-static-runtime/2.0-domain.spectec": [(1,7)],
    "specs/p4/2-static-runtime/2.7-compile-time-known.spectec": [(1,7)],
    "specs/p4/3-operations/3-operations.spectec": [(860,884)],
    "specs/p4/2-static-runtime/2.1.2-value-aux.spectec": [(32,46)],
    "targets/p4/builtins/numerics.ml": [(98,116)],
    "lib/common/attempt.ml": [(35,46)],
    "lib/interp/eval_il/interp.ml": [(1105,1163),(1219,1287)],
    "lib/rewrite/translate/gensym.ml": [(68,71)],
    "replay_witness/main.ml": [(22,26),(28,49)],
}
source_paths=list(source_ranges)
source_evidence=[]
for name,ranges in source_ranges.items():
    path=ARCHIVE/name;lines=pinned(path).splitlines()
    source_evidence.append(dict(path=str(path),sha256=sha(path),main_manifest_pin_verified=True,excerpts=[dict(first_line=lo,last_line=hi,lines=[dict(number=i,text=lines[i-1]) for i in range(lo,hi+1)]) for lo,hi in ranges]))
write("source-evidence.json",dict(main_manifest_sha256=EXPECTED_MANIFEST,files=source_evidence))
# Construct the source-valued input independently. No candidate module is imported.
def node(symbol,*args):return symbol,tuple(args)
def nat(n):
    assert type(n) is int and n>=0
    if n==0:return node("bzero")
    value=node("bone")
    for bit in bin(n)[3:]:value=node("bd"+bit,value)
    return value
def integer(n):return node("int_pos" if n>=0 else "int_neg",nat(abs(n)))
def seq(items):
    value=node("nil")
    for item in reversed(items):value=node("cons",item,value)
    return value
def word(width,value):return node("variant_integerLiteral_W_2",nat(width),integer(value))
def decimal(value):return node("variant_integerLiteral_D_1",integer(value))
def typed(value,typ):return node("variant_typedExpressionIR_hash_2",value,node("variant_expressionNoteIR_lparen___rparen_2",typ,node("variant_ctk_CTK_0")))
empty=node("variant_set_lbrace___rbrace_1",node("nil"))
context=node("struct_instContext",node("nil"),node("struct_globalInstLayer",empty,empty,empty,empty),node("struct_blockInstLayer",empty,empty,empty,empty),node("struct_localInstLayer",empty,seq([empty])))
state=seq([node("chr",nat(ord(c))) for c in "FRESH"])
cursor=node("variant_cursor_GLOBAL_0")
base=typed(word(8,171),node("variant_fixedBitTypeIR_BIT__lt___gt_1",nat(8)))
second=typed(decimal(3),node("variant_intTypeIR_INT_0"))
third=typed(decimal(1),node("variant_intTypeIR_INT_0"))
expression=typed(node("variant_sliceAccessExpressionIR_lbrack___colon___rbrack_3",base,second,third),node("variant_fixedBitTypeIR_BIT__lt___gt_1",nat(3)))
start=node("Expr_inst",cursor,context,empty,expression,state)
assert t.is_ground(start,variables)
ground=read_json(CANDIDATE/"ground-input.json")
for name,value in dict(context=context,store=empty,state=state,base=base,second=second,third=third,expression=expression,start=start).items():assert t.parse(ground[name])==value,name
first_matches=[]
for i,(lhs,rhs) in enumerate(rules):
    if t.bindings(lhs,start,variables) is not None:first_matches.append(line_numbers[i])
assert first_matches==[5653,5658]
branches=[];finals=[]
for branch,steps,first_line,wanted in [("range",3254,5653,(3,5)),("offset",2126,5658,(1,1))]:
    rec=read_json(CANDIDATE/(branch+"-trs-replay.json"))
    assert Path(rec["input"]).resolve()==trs.resolve()
    assert rec["input_sha256"]==sha(trs)
    assert rec["unchanged_rules_loaded"]==6202
    assert t.parse(rec["start"])==start
    assert rec["steps"]==len(rec["path"])==steps
    assert rec["path"][0]["source_line"]==first_line and rec["path"][0]["position"]==[]
    current=start;events=[];rule_counts=collections.Counter();premise_inputs=[];operation_inputs=[]
    for i,step in enumerate(rec["path"]):
        number=step["rule"]
        assert type(number) is int and 1<=number<=len(rules)
        lhs,rhs=rules[number-1]
        redex=t.at(current,step["position"])
        current=t.verify_step(current,step,variables,rules,line_numbers)
        rule_counts[number]+=1
        if lhs[0]=="Expr_inst":premise_inputs.append(redex)
        if lhs[0] in {"d_bitacc_range_op","d_bitacc_offset_op"}:operation_inputs.append(redex)
        if lhs[0]=="Expr_inst" or lhs[0] in {"u_1993","u_1994","u_1995","u_1996","u_1997","u_1998","u_1999","u_2000","d_bitacc_range_op","d_bitacc_offset_op"}:
            events.append(dict(step_zero_based=i,rule=number,source_line=step["source_line"],position=step["position"],redex_head=lhs[0]))
    assert premise_inputs==[start,*[node("Expr_inst",cursor,context,empty,e,state) for e in (base,second,third)]]
    assert operation_inputs==[node("d_bitacc_"+branch+"_op",word(8,171),decimal(3),decimal(1))]
    expected=node("tuple",node("tuple",empty,word(*wanted)),state)
    assert current==expected==t.parse(rec["final"])==t.parse(rec["expected"])
    assert t.is_ground(current,variables)
    assert t.is_normal(current,variables,rules)
    count_positions=sum(1 for _ in t.positions(current))
    # Genuine corruptions must be rejected by the same independent step verifier.
    bad=dict(rec["path"][0]);bad["after"]=rec["final"]
    try:t.verify_step(start,bad,variables,rules,line_numbers)
    except ValueError:pass
    else:raise AssertionError("forged first-step jump accepted")
    branches.append(dict(branch=branch,steps_checked=steps,all_steps_ground_and_chained=True,all_rule_numbers_lines_positions_substitutions_verified=True,final_normal_form=True,final_positions=count_positions,normal_form_rule_match_attempts=count_positions*len(rules),decoded_width=wanted[0],decoded_value=wanted[1],store_unchanged=True,gensym_state_unchanged=True,three_source_literal_inputs_exact=True,helper_arguments_exact=True,initial_source_line=first_line,unique_rules_used=len(rule_counts),core_events=events))
    finals.append(current)
assert finals[0]!=finals[1]
# Arithmetic is an independent check of source helper outputs, not a replay shortcut.
assert 0<=171<2**8 and 0<=1<=3<8
range_width=3+1-1;range_value=(171>>1)&((1<<range_width)-1)
offset_width=1;offset_high=3+offset_width-1;offset_value=(171>>3)&((1<<offset_width)-1)
assert (range_width,range_value)==(3,5)
assert (offset_width,offset_value)==(1,1) and offset_high==3
native=[]
for name,expected_lines in [("first-match-v3",["RESULT { [] }","RESULT 3 w 5"]),("shared-premises",["RESULT 8 w 171","RESULT d 3","RESULT d 1","RESULT 3 w 5","RESULT 1 w 1"])]:
    cmd=read_json(CANDIDATE/(name+".command.json"));probe=CANDIDATE/(name+".spectec")
    read_text(probe)
    assert cmd["probe_sha256"]==sha(probe) and cmd["exit_code"]==0
    assert Path(cmd["argv"][2]).resolve()==probe.resolve()
    output=read_text(CANDIDATE/(name+".stdout"));error=read_text(CANDIDATE/(name+".stderr"))
    assert "FULL_SPEC_ELAB_OK files=79; calling ReplayProbe(0)" in output.splitlines()
    assert all(line in output.splitlines() for line in expected_lines) and error==""
    native.append(dict(name=name,recorded_probe_hash_matches=True,recorded_success_and_expected_output=True,rerun_in_independent_review=False))
for path,digest in read_hashes.items():assert sha(Path(path))==digest,path
write("input-hashes.json",dict(files=read_hashes))
report=dict(validated_at_kst=datetime.datetime.now(datetime.timezone(datetime.timedelta(hours=9))).isoformat(),status="PASS",independent_implementation="independent_trs.py; no candidate replay imports",cpu_affinity=sorted(os.sched_getaffinity(0)),main_manifest_sha256=EXPECTED_MANIFEST,trs_sha256=sha(trs),rules_checked=6202,ground_steps_checked=5380,source_paths_pinned_to_main_manifest=source_paths,same_ground_start=True,independently_reconstructed_source_encoding_matches=True,initial_root_matches_source_lines=first_matches,branches=branches,distinct_ground_normal_forms=True,source_arithmetic=dict(range=dict(base=171,high=3,low=1,width=range_width,value=range_value),offset=dict(base=171,low=3,width=offset_width,high=offset_high,value=offset_value)),native_record_checks=native,referenced_input_hashes_unchanged=len(read_hashes),solver_runs=0,builds=0,source_interpreter_runs_in_this_review=0,elapsed_seconds=time.monotonic()-begin,claim_limits=["The frozen unordered TRS has a verified non-joinable ground peak.","The two declarative Expr_inst relation rules admit the same typed meta-value through the same three literal premises and different helper results.","The native first-success interpreter is not shown to execute nondeterministically.","The constructed CTK-annotated IR is not accompanied by an end-to-end P4 typechecker reachability witness.","No global termination claim, function-clause semantics extrapolation, or after-fix execution claim is made."])
write("verification.json",report)
print(json.dumps({k:v for k,v in report.items() if k not in {"branches","source_paths_pinned_to_main_manifest"}},ensure_ascii=False,indent=2))
