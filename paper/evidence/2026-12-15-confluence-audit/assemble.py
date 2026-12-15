#!/usr/bin/env python3
"""Assemble reviewed representative records without changing measured input data."""
import collections,csv,hashlib,json,pathlib,re
OUT=pathlib.Path(__file__).resolve().parent
ROOT=OUT.parents[2]
review_status=json.loads((OUT/'claude-adversarial-review/status.json').read_text())
review_findings=json.loads((OUT/'claude-adversarial-review/findings.json').read_text())
review_complete=bool(review_findings.get('coverage_complete') and review_findings.get('dispositions_complete'))
review_note=('Claude 적대적 검토와 지적별 로컬 처리를 완료했다. [검토와 처리 결과](claude-adversarial-review/dispositions.md).' if review_complete else 'Claude 검토 또는 지적별 처리 진행 중이다. [현재 상태](claude-adversarial-review/status.json).')
targets=json.loads((OUT/'targets.json').read_text())
expected={r['representative']:r for r in targets}
groups={};assignments=[]
for batch in sorted((OUT/'batches').glob('batch-*')):
 assigned=json.loads((batch/'assignment.json').read_text());names=[r['representative'] for r in assigned]
 assignments+=names
 rows=[json.loads(x) for x in (batch/'results.jsonl').read_text().splitlines() if x.strip()]
 assert len(rows)==len(names) and {r['representative'] for r in rows}==set(names),batch
 for r in rows:
  rep=r['representative'];assert rep not in groups and r['verdict'] in ['TRUE','FALSE','UNKNOWN']
  assert r['reason'] and r['scope'] and r['source_refs']
  # Preserve immutable worker assessment and separately record integration.
  r=dict(r,batch=batch.name,subagent_verdict=r['verdict'],subagent_scope=r['scope'],global_ctrs_verdict='UNKNOWN')
  evidence=r['evidence'];rel,sep,anchor=evidence.partition('#')
  ep=batch/rel;assert ep.is_file(),ep
  if anchor:
   text=ep.read_text()
   if f'{{#{anchor}}}' in text and f'id="{anchor}"' not in text:
    text=text.replace(f'{{#{anchor}}}',f'<a id="{anchor}"></a>')
    ep.write_text(text)
   assert f'id="{anchor}"' in text or f'name="{anchor}"' in text or anchor in text, (rep,anchor)
  r['evidence']=str(ep.relative_to(OUT))+(('#'+anchor) if anchor else '')
  for ref in r['source_refs']:
   p,_,line=ref.rpartition(':');assert (ROOT/p).is_file(),ref
   assert 1<=int(line)<=len((ROOT/p).read_text().splitlines()),ref
  groups[rep]=r
assert len(assignments)==len(set(assignments))==394
assert set(groups)==set(expected)
verification=json.loads((OUT/'runtime/verification.json').read_text());assert verification['passed']
partition=groups['$partition_parameterListIR']
partition.update(verdict='FALSE',scope='Closed ground original-source call on declared parameterIR*, nameIR*, nameIR* inputs; raw helper inputs, not accepted P4 reachability.',classification='raw_input_only',counterexample='runtime/README.md',integration_reason='Same declared-type input p=_EMPTY IN BOOL "x" eps, D=O=["x"] enables default and optional clauses; original IL/SL determinism checks confirm both; retained original clause observations return (eps,[p],eps) and (eps,eps,[p]), distinct constructor normal forms. Runtime verification passed; accepted P4 defect not established.',integration_evidence=['runtime/README.md','runtime/verification.json'])
# Optional explicit parent adjudications, never inferred from checker outcome.
p=OUT/'local-review/overrides.json'
if p.exists():
 for change in json.loads(p.read_text()):
  rep=change['representative'];assert rep in groups
  groups[rep].update({k:v for k,v in change.items() if k!='representative'})
p=OUT/'claude-adversarial-review/overrides.json'
if p.exists():
 for change in json.loads(p.read_text()):
  rep=change['representative'];assert rep in groups
  groups[rep]['pre_claude_verdict']=groups[rep]['verdict']
  groups[rep].update({k:v for k,v in change.items() if k!='representative'})
for r in groups.values():
 r['scope_before_normalization']=r['scope']
 r['input_scope']='finite_ground_declared_typed_values'
 r['semantic_scope']='original_source_ground_call'
 r['scope']='Original source-call reductions on finite ground values accepted at the declared input types, including premise and RHS helper reductions. Totality, accepted-P4 reachability and arbitrary global CTRS confluence are separate, unproved claims.'
 if r['verdict']=='FALSE':r['scope']+=' raw_input_only describes the demonstrated witness; it does not prove all-route unreachability from accepted P4.'
expanded=[]
for target in targets:
 rep=target['representative'];r=groups[rep]
 for member in target['members']:
  record=dict(r,definition=member['symbol'],tool_result=member['verdict'],source_mapping=target['source_maps'][member['symbol']])
  expanded.append(record)
assert len(expanded)==len({r['definition'] for r in expanded})==398
measured=list(csv.DictReader((ROOT/'paper/data/evaluation-2026-12-15/confluence/definition-outcomes.tsv').open(),delimiter='\t'))
assert {r['definition'] for r in expanded}=={r['symbol'] for r in measured if r['verdict'] in ['YES','MAYBE']}
expanded.sort(key=lambda r:r['definition'])
(OUT/'group-results.json').write_text(json.dumps(list(groups.values()),ensure_ascii=False,indent=2)+'\n')
(OUT/'results.json').write_text(json.dumps(expanded,ensure_ascii=False,indent=2)+'\n')
fields=['정의','도구 결과','검토 판정','근거']
def evidence(r):
 reason=r.get('integration_reason',r['reason'])
 links=[f"[원본 규칙 검토]({r['evidence']})"]
 for p in r.get('integration_evidence',[]):links.append(f'[{p}]({p})')
 return reason+' '+' '.join(links)+'; 범위: '+r['scope']+'; [CRC 조건](local-review/crc-conditions.md).'
with (OUT/'results.tsv').open('w',newline='') as f:
 w=csv.writer(f,delimiter='\t');w.writerow(fields)
 for r in expanded:w.writerow([r['definition'],r['tool_result'],r['verdict'],evidence(r)])
def escape(s):return s.replace('|','\\|').replace('\n',' ')
lines=['# 합류성 검토 표','', '범위는 원본 정의의 유한한 ground 값 입력에 대한 source-call 합류성이다. 생성된 CTRS 전체 합류성은 모든 항목에서 별도 미확정이다. TRUE는 각 근거의 입력 계약과 유한 정규화·분기 합류 논증에 한정한다. FALSE의 적용 범위는 원시 helper 입력이다. '+review_note+'','', '| 정의 | 도구 결과 | 검토 판정 | 근거 |','| --- | --- | --- | --- |']
for r in expanded:lines.append('| '+' | '.join(map(escape,[r['definition'],r['tool_result'],r['verdict'],evidence(r)]))+' |')
(OUT/'summary.md').write_text('\n'.join(lines)+'\n')
summary={'definitions':398,'representatives':394,'definition_verdicts':dict(collections.Counter(r['verdict'] for r in expanded)),'representative_verdicts':dict(collections.Counter(r['verdict'] for r in groups.values())),'tool_by_verdict':{v:dict(collections.Counter(r['verdict'] for r in expanded if r['tool_result']==v)) for v in ['YES','MAYBE']},'global_ctrs_confluence':'UNKNOWN for all targets; no global proof inferred','confirmed_counterexample_groups':['$partition_parameterListIR'],'actual_accepted_p4_defects_established':0,'claude_review':review_status['state'],'overall_complete':review_complete}
(OUT/'summary.json').write_text(json.dumps(summary,ensure_ascii=False,indent=2)+'\n')
print(json.dumps(summary,ensure_ascii=False,indent=2))
