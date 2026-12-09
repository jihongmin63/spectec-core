#!/usr/bin/env python3
"""Evidence integrity checks only. This is not a semantics/confluence checker."""
from pathlib import Path
import collections,datetime,hashlib,html,json,re
from zoneinfo import ZoneInfo
OUT=Path(__file__).resolve().parent; ROOT=OUT.parents[2]
def sha(p):return hashlib.sha256(p.read_bytes()).hexdigest()
initial=json.loads((OUT/'initial-preservation.json').read_text())
changed=[p for p,h in initial.items() if not (ROOT/p).is_file() or sha(ROOT/p)!=h]
assert not changed,changed
rows=[]; corrections=[]
for p in sorted(OUT.glob('*.result.json')):
 r=json.loads(p.read_text()); stem=p.name.removesuffix('.result.json')
 req=json.loads((OUT/(stem+'.request.json')).read_text()); raw=(OUT/(stem+'.html')).read_text()
 assert req['tool']==r['tool'] and req['timeout']=='5'
 assert hashlib.sha256(req['problem'].encode()).hexdigest()==r['input_sha256']
 assert req['problem']==(OUT/(r['case']+'.ari')).read_text()
 assert r['http_status']==200 and r['tool'] in raw
 m=re.search(r'<span class="font-semibold text-[^"]+">([^<]+)</span>(?:<span[^>]*>([^<]*)</span>)?<div class="min-w-16">([^<]+)</div>',raw)
 assert m,p
 if r['verdict']!=m[1]:corrections.append(dict(file=p.name,recorded=r['verdict'],html_verdict=m[1],reason='initial parser did not allow the service Timeout annotation span'))
 r['verdict']=m[1]; r['service_annotation']=m[2];r['service_time']=m[3]
 r['input_acceptance_confirmed']='Succeeded in reading' in (OUT/(stem+'.txt')).read_text() if r['tool'].endswith('/CO3') else bool((OUT/(stem+'.txt')).read_text().strip())
 rows.append(r)
rows.sort(key=lambda r:r['started_kst'])
assert all(rows[i]['ended_kst']<=rows[i+1]['started_kst'] for i in range(len(rows)-1)), 'overlapping remote runs'
assert all(r['input_acceptance_confirmed'] for r in rows if r['tool'].endswith('/CO3'))
static=json.loads((OUT/'static-only-expected.json').read_text())
answers=re.findall(r'^result T: (.*)$',(OUT/'static-only.stdout').read_text(),re.M)
assert len(answers)==len(static)==20
assert all(re.sub(r'\s+','',a)==e['answer'] for a,e in zip(answers,static))
assert not (OUT/'static-only.stderr').read_text().strip()
assert not (OUT/'source-boundaries.stderr').read_text().strip()
original=(OUT/'source-boundaries.stdout').read_text()
for witness in ['cat(cons(cons(a, b), nil), nil)','cons(cons(a, b), nil)','N:[Val] --> Z','N:[Val] --> p(c)','cons(a, cat(a, nil))']:
 assert witness in original,witness
step=json.loads((OUT/'step-fragment-results.json').read_text())
step_answers=re.findall(r'^result T: (.*)$',(OUT/'step-fragment.stdout').read_text(),re.M)
assert len(step_answers)==len(step['queries'])==17
assert all(a==q['actual'] and (a=='tt')==q['expected_tt'] for a,q in zip(step_answers,step['queries']))
assert not (OUT/'step-fragment.stderr').read_text().strip()
result={'step_fragment_queries_passed':17,'audited_kst':datetime.datetime.now(ZoneInfo('Asia/Seoul')).isoformat(),'preserved_existing_files':len(initial),'changed_existing_files':changed,'remote_requests':len(rows),'remote_runs_serial':True,'tool_counts':dict(collections.Counter(r['tool'] for r in rows)),'all_result_counts':dict(collections.Counter(r['verdict'] for r in rows)),'translation_result_counts':dict(collections.Counter(r['verdict'] for r in rows if not r['case'].startswith('service-control'))),'static_fragment_queries_passed':20,'parse_corrections':corrections,'first_started_kst':rows[0]['started_kst'],'last_ended_kst':rows[-1]['ended_kst'],'qualified_success_candidates':0}
(OUT/'results.json').write_text(json.dumps(rows,indent=2)+'\n')
(OUT/'validation.json').write_text(json.dumps(result,indent=2)+'\n')
print(json.dumps(result,indent=2))
