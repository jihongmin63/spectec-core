#!/usr/bin/env python3
"""Bookkeeping for manually authored review; no semantic tool execution."""
from pathlib import Path
from collections import defaultdict, Counter
import json, csv, re, hashlib, datetime, os
OUT=Path(__file__).resolve().parent
REPO=OUT.parents[3]
MAP=OUT.parent/'source-map/source-map.json'
sha=lambda p:hashlib.sha256(p.read_bytes()).hexdigest()
def dump(name,obj): (OUT/name).write_text(json.dumps(obj,ensure_ascii=False,indent=2)+'\n')
def location_key(l):
 return (l['repository_path'],l['start_line'],l['start_column_zero_based'],l['end_line'],l['end_column_zero_based'])
def location_text(l): return f"{l['repository_path']}:{l['start_line']}-{l['end_line']}"
scope=json.loads((OUT/'scope.json').read_text())
source_map=json.loads(MAP.read_text())
manual=json.loads((OUT/'manual-notes.json').read_text())
rs=scope['roots']
expected=[r for r in source_map['roots'] if r['source_declaration']['repository_path'].startswith(tuple(scope['prefixes']))]
checks=[]
def check(name,ok):
 assert ok,name
 checks.append({'check':name,'passed':True})
check('frozen map hash',sha(MAP)==scope['source_map_sha256'])
check('scope records exactly equal source map filtered records',rs==expected)
check('exact root keys, no missing or surplus manual note',set(manual)=={r['root'] for r in rs})
check('124 distinct roots',len(rs)==len(manual)==len({r['root'] for r in rs})==124)
files={}
for r in rs:
 for l in [r['source_declaration']]+[c['location'] for c in r['source_clauses']]:
  p=Path(l['file'])
  if p not in files:
   files[p]={'path':str(p),'repository_path':l['repository_path'],'sha256':sha(p),'lines':p.read_text().splitlines()}
  check('mapped source hash '+location_text(l),files[p]['sha256']==l['source_file_sha256'])
raw_defs=defaultdict(list)
for p,item in files.items():
 for line_no,line in enumerate(item['lines'],1):
  m=re.match(r"^(def|rule)\s+(\$?[A-Za-z_][A-Za-z0-9_']*)",line)
  if m: raw_defs[m.group(2)].append((str(p),line_no))
coverage=[];clauses=[];notes=[];text=[
 'surface / dynamic-runtime / instantiation 사전 수동 source review',
 '역사 commit: '+scope['source_commit'],
 '모든 note는 사람이 전체 선언·절을 읽어 작성했다. 정량 결과는 coverage bookkeeping이다.',
 'solver verdict를 읽어 선정한 최종 noYES+MAYBE 감사가 아니다. 완전한 종료성/합류성 증명도 아니다.',
 '같은 rule label이 반복될 수 있어 root + 실제 파일/좌표 + source_clause_index로 식별한다.','']
for index,r in enumerate(rs,1):
 root=r['root'];n=manual[root];note_id=f'SI-{index:03d}'
 check(root+' observations nonempty',set(n)=={'progress_and_dependencies','overlap_and_boundaries','known_mechanism_link','functional_note'} and all(n.values()))
 check(root+' clause count exact',len(r['source_clauses'])==r['source_clause_count'])
 expected_starts=[(c['location']['file'],c['location']['start_line']) for c in r['source_clauses']]
 check(root+' source-map clauses equal independently found def/rule lines',sorted(expected_starts)==sorted(raw_defs[r['original_symbol']]))
 calls=set();relcalls=set()
 for c in r['source_clauses']:
  l=c['location'];lines=files[Path(l['file'])]['lines'][l['start_line']-1:l['end_line']]
  body='\n'.join(lines)
  # first definition/rule header is removed only for the textual call index
  body=re.sub(r'^(?:def|rule)\s+'+re.escape(r['original_symbol']), '',body,count=1)
  calls.update('$'+x for x in re.findall(r"\$([A-Za-z_][A-Za-z0-9_']*)",body))
  relcalls.update(re.findall(r'^\s*--\s+([A-Za-z_][A-Za-z0-9_]*)\s*:',body,re.M))
  clauses.append({'root':root,'note_id':note_id,'source_clause_index':c['source_clause_index'],
   'rule_label':c['rule_label'],'repository_path':l['repository_path'],'start_line':l['start_line'],'end_line':l['end_line'],
   'start_column_zero_based':l['start_column_zero_based'],'end_column_zero_based':l['end_column_zero_based'],
   'source_file_sha256':l['source_file_sha256'],'read_status':'entire clause manually read'})
 notes.append({'note_id':note_id,'mapping_key':{'root':root,'kind':r['kind'],'original_symbol':r['original_symbol'],'declaration_location_key':location_key(r['source_declaration'])},
  'source_declaration':r['source_declaration'],'source_clauses':r['source_clauses'],'empty':r['empty'],
  'manual_observation':n,'named_function_occurrences_textual':sorted(calls),'relation_premise_occurrences_textual':sorted(relcalls),
  'direct_self_reference_textual':r['original_symbol'] in calls|relcalls,
  'new_confirmed_property_defect':False})
 coverage.append({'root':root,'note_id':note_id,'kind':r['kind'],'original_symbol':r['original_symbol'],
  'mapping_class':r['mapping_class'],'empty':str(r['empty']).lower(),'declaration_location_key':json.dumps(location_key(r['source_declaration']),ensure_ascii=False),
  'source_clause_count':len(r['source_clauses']),'all_clause_locations':' | '.join(location_text(c['location']) for c in r['source_clauses']),
  'all_read':True})
 text += [f'[{note_id}] {root} ({r["kind"]})','original: '+r['original_symbol'],
          'declaration: '+location_text(r['source_declaration']),
          'all clauses: '+(' | '.join(location_text(c['location']) for c in r['source_clauses']) or '(none; declaration only)'),
          'named functions: '+(', '.join(sorted(calls)) or '(none)'),
          'relation premises: '+(', '.join(sorted(relcalls)) or '(none)'),
          '진행·호출: '+n['progress_and_dependencies'],
          '중첩·경계: '+n['overlap_and_boundaries'],
          '기존 메커니즘 연결: '+n['known_mechanism_link'],
          '별도 기능 메모: '+n['functional_note'],'']
for name,records in [('coverage.tsv',coverage),('clauses.tsv',clauses)]:
 with (OUT/name).open('w') as f:
  w=csv.DictWriter(f,fieldnames=list(records[0]),delimiter='\t',lineterminator='\n');w.writeheader();w.writerows(records)
(OUT/'review.txt').write_text('\n'.join(text)+'\n')
dump('review.json',{'source_commit':scope['source_commit'],'source_map_sha256':scope['source_map_sha256'],
 'status':'verdict-blind prior manual source review; not final selected-root audit','notes':notes})
before=json.loads((OUT/'protected-before.json').read_text());after=[]
for item in before['files']:
 p=Path(item['path']);h=sha(p);check('protected unchanged '+str(p),h==item['sha256'])
 after.append({'path':str(p),'sha256':h,'bytes':p.stat().st_size})
dump('protected-after.json',{'at_kst':datetime.datetime.now(datetime.timezone(datetime.timedelta(hours=9))).isoformat(),'files':after})
check('358 clauses covered',len(clauses)==358)
check('empty hook recorded',[(r['root'],r['source_clause_count']) for r in rs if r['empty']]==[('$init_objectState',0)])
check('requested CPU affinity',set(os.sched_getaffinity(0)) <= {14,15,30,31})
summary={'source_commit':scope['source_commit'],'roots':len(rs),'original_declarations':len(notes),'source_clauses':len(clauses),
 'root_kinds':dict(Counter(r['kind'] for r in rs)),
 'by_declaration_directory':dict(Counter(r['source_declaration']['repository_path'].split('/')[3] for r in rs)),
 'declaration_and_clause_source_files':len(files),
 'roots_with_clause_outside_declaration_file':sum(any(c['location']['file']!=r['source_declaration']['file'] for c in r['source_clauses']) for r in rs),
 'clauses_outside_declaration_file':sum(c['location']['file']!=r['source_declaration']['file'] for r in rs for c in r['source_clauses']),
 'empty_roots':['$init_objectState'],'protected_hashes_unchanged':len(after),
 'new_confirmed_termination_defects':0,'new_confirmed_confluence_defects':0,
 'unconfirmed_property_candidates':['Expr_inst range/offset same-colon-head; manual concrete result calculation and preserved TRS branches, no ground fork replay'],
 'solver_runs':0,'interpreter_runs':0,'translator_runs':0,'build_runs':0,
 'cpu_affinity':sorted(os.sched_getaffinity(0)),'checks_passed':len(checks),'checks':checks}
dump('verification.json',summary)
print(json.dumps({k:v for k,v in summary.items() if k!='checks'},ensure_ascii=False,indent=2))
