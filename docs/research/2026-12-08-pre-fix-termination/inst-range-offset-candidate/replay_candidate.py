#!/usr/bin/env python3
"""Finite ground reductions using every unchanged rule of the frozen Expr_inst TRS.
Select each legal initial root rewrite; subsequent strategy is leftmost-innermost.
No builtin shortcuts, rule filtering, solver, source rewriting, or term rewriting
outside input-file rules. Imported replay_trs.replay independently checks traces.
"""
import sys
sys.dont_write_bytecode=True
from pathlib import Path
import importlib.util,collections,json,hashlib,time,os,datetime,re
OUT=Path(__file__).resolve().parent
UTIL=OUT.parent/'replay_trs.py'
spec=importlib.util.spec_from_file_location('frozen_replay_trs',UTIL)
r=importlib.util.module_from_spec(spec);spec.loader.exec_module(r)
REPO=OUT.parents[3]
TRS=REPO/'sweeps/termination-pre-fix-20261208/inputs/root-9c3d00340c9849d1810deafe2777d72f.trs'
def t(name,*args):return name,tuple(args)
def nat(n):
 assert n>=0
 return t('bzero') if n==0 else t('bone') if n==1 else t('bd1' if n%2 else 'bd0',nat(n//2))
def integer(n):return t('int_neg' if n<0 else 'int_pos',nat(abs(n)))
def lst(values):
 result=t('nil')
 for v in reversed(values):result=t('cons',v,result)
 return result
def word(width,value):return t('variant_integerLiteral_W_2',nat(width),integer(value))
def decimal(value):return t('variant_integerLiteral_D_1',integer(value))
def typed(value,typ):return t('variant_typedExpressionIR_hash_2',value,t('variant_expressionNoteIR_lparen___rparen_2',typ,t('variant_ctk_CTK_0')))
text=TRS.read_text();variables=set();rules=[];source_lines=[]
for line_no,line in enumerate(text.splitlines(),1):
 if line.startswith('(VAR'):variables=set(line[4:].rstrip(')').split())
 m=re.fullmatch(r'  (.*?) -> (.*)',line)
 if m:rules.append((r.parse_term(m[1]),r.parse_term(m[2])));source_lines.append(line_no)
byhead=collections.defaultdict(list)
for number,(lhs,rhs) in enumerate(rules,1):byhead[lhs[0]].append((number,lhs,rhs))
def ground(term):return term[0] not in variables and all(ground(x) for x in term[1])
def root_matches(term):
 for number,lhs,rhs in byhead[term[0]]:
  bindings={}
  if r.match(lhs,term,variables,bindings):
   assert all(ground(x) for x in bindings.values())
   yield r.substitute(rhs,variables,bindings),number,[],bindings
def innermost(term):
 for index,child in enumerate(term[1]):
  found=list(innermost(child))
  if found:
   for nxt,number,pos,bindings in found:yield r.replace(term,[index],nxt),number,[index]+pos,bindings
   return
 yield from root_matches(term)
def any_redex(term):
 for _,number,_,_ in root_matches(term):return number
 for child in term[1]:
  found=any_redex(child)
  if found:return found
 return None
empty=t('variant_set_lbrace___rbrace_1',t('nil'))
ic=t('struct_instContext',t('nil'),t('struct_globalInstLayer',empty,empty,empty,empty),t('struct_blockInstLayer',empty,empty,empty,empty),t('struct_localInstLayer',empty,lst([empty])))
state=lst([t('chr',nat(ord(ch))) for ch in 'FRESH'])
base=typed(word(8,171),t('variant_fixedBitTypeIR_BIT__lt___gt_1',nat(8)))
hi=typed(decimal(3),t('variant_intTypeIR_INT_0'))
lo=typed(decimal(1),t('variant_intTypeIR_INT_0'))
expr=typed(t('variant_sliceAccessExpressionIR_lbrack___colon___rbrack_3',base,hi,lo),t('variant_fixedBitTypeIR_BIT__lt___gt_1',nat(3)))
start=t('Expr_inst',t('variant_cursor_GLOBAL_0'),ic,empty,expr,state)
assert ground(start)
initial=list(root_matches(start))
assert [source_lines[x[1]-1] for x in initial]==[5653,5658]
input_record={'source_notation':'GLOBAL empty_instContext empty_store |- ((8 W 171 # (BIT<8> CTK)) [(D 3 # (INT CTK)) : (D 1 # (INT CTK))]) # (BIT<3> CTK)',
 'state_source':'translate/gensym.ml seed_text = FRESH; structural character list',
 'context':r.show(ic),'store':r.show(empty),'state':r.show(state),'base':r.show(base),'second':r.show(hi),'third':r.show(lo),'expression':r.show(expr),'start':r.show(start),
 'source_validity':'79-file native call-only first-match-v3.spectec elaboration/evaluation succeeds; manually identical constructor encoding',
 'root_match_source_lines':[source_lines[x[1]-1] for x in initial]}
(OUT/'ground-input.json').write_text(json.dumps(input_record,indent=2)+'\n')
summary=[]
for branch,first,expected_value in zip(['range','offset'],initial,[word(3,5),word(1,1)]):
 current=start;steps=[];begin=time.monotonic();expected=t('tuple',t('tuple',empty,expected_value),state)
 def record(choice):
  global current
  nxt,number,position,bindings=choice
  step={'rule':number,'source_line':source_lines[number-1],'position':position,'substitution':{k:r.show(v) for k,v in sorted(bindings.items())},'before':r.show(current),'after':r.show(nxt)}
  assert ground(nxt)
  steps.append(step);current=nxt
 record(first)
 while len(steps)<10000 and time.monotonic()-begin<30:
  choices=list(innermost(current))
  if not choices:break
  record(choices[0])
 reached=current==expected
 irreducible=any_redex(current) is None
 replayed=r.replay(steps,start,variables,rules)
 assert replayed==current
 result={'branch':branch,'input':str(TRS),'input_sha256':hashlib.sha256(TRS.read_bytes()).hexdigest(),'utility_sha256':hashlib.sha256(UTIL.read_bytes()).hexdigest(),'unchanged_rules_loaded':len(rules),
  'start':r.show(start),'expected':r.show(expected),'final':r.show(current),'expected_reached':reached,'final_is_normal_form_all_positions_all_rules':irreducible,
  'independent_replay_passed':True,'steps':len(steps),'elapsed_seconds':time.monotonic()-begin,'initial_source_line':source_lines[first[1]-1],'path':steps,
  'scope':'Unordered frozen ground TRS only. No source nonconfluence claim; native interpreter chooses first successful source rule.'}
 (OUT/(branch+'-trs-replay.json')).write_text(json.dumps(result,indent=2)+'\n')
 summary.append({k:v for k,v in result.items() if k not in ['start','expected','final','path']})
 print(json.dumps(summary[-1]),flush=True)
 assert reached and irreducible,(branch,r.show(current),len(steps))
assert word(3,5)!=word(1,1)
(OUT/'trs-summary.json').write_text(json.dumps({'at_kst':datetime.datetime.now(datetime.timezone(datetime.timedelta(hours=9))).isoformat(),'cpu_affinity':sorted(os.sched_getaffinity(0)),'branches':summary,'same_ground_start':True,'distinct_normal_forms':True,'rules_changed':False,'builtin_shortcuts':False,'solver_runs':0},indent=2)+'\n')
