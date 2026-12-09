"""Materialize manually reviewed notes and check their exact historical coverage.
Only source-review-static-ir/ receives generated artifacts; no solver is executed.
"""
import collections,csv,datetime,hashlib,json,os,re
from pathlib import Path

OUT=Path(__file__).resolve().parent
MAP=OUT.parent/'source-map/source-map.json'
def sha(p):return hashlib.sha256(p.read_bytes()).hexdigest()
def write(name,value):(OUT/name).write_text(json.dumps(value,ensure_ascii=False,indent=2)+'\n')
data=json.loads(MAP.read_text());notes=json.loads((OUT/'manual-notes.json').read_text())
rows=[r for r in data['roots'] if any('/'+d+'/' in r['source_declaration']['repository_path'] for d in ('2-static-runtime','4-p4-ir'))]
groups=collections.defaultdict(list)
for r in rows:
 d=r['source_declaration'];groups[(d['repository_path'],d['start_line'],d['end_line'],r['original_symbol'])].append(r)
assert len(rows)==145 and len(groups)==116
assert set(notes)=={k[3] for k in groups}, {'missing':sorted({k[3] for k in groups}-set(notes)), 'extra':sorted(set(notes)-{k[3] for k in groups})}
files={};unique_lines=collections.defaultdict(set);declarations=[];root_coverage=[];clause_coverage=[];edges=[]
for number,(key,rs) in enumerate(sorted(groups.items()),1):
 representative=rs[0];decl=representative['source_declaration'];path=Path(decl['file']);name=key[3]
 if str(path) not in files:
  actual=sha(path);assert actual==decl['source_file_sha256'],str(path)
  files[str(path)]=dict(path=str(path),repository_path=decl['repository_path'],sha256=actual,lines=path.read_text().splitlines())
 lines=files[str(path)]['lines'];group_id=f'D{number:03d}'
 def region(loc):
  assert loc['file']==loc['end_file']==str(path)
  assert loc['source_file_sha256']==files[str(path)]['sha256']
  a,b=loc['start_line'],loc['end_line'];assert 1<=a<=b<=len(lines)
  unique_lines[str(path)].update(range(a,b+1))
  return dict(start_line=a,end_line=b,text='\n'.join(lines[a-1:b]))
 dregion=region(decl);clauses=[];calls=set()
 expected_regions=[(c['location']['start_line'],c['location']['end_line'],c['rule_label']) for c in representative['source_clauses']]
 for r in rs:
  assert r['source_clause_count']==len(expected_regions)
  assert [(c['location']['start_line'],c['location']['end_line'],c['rule_label']) for c in r['source_clauses']]==expected_regions
  root_coverage.append(dict(root=r['root'],kind=r['kind'],declaration_id=group_id,original_symbol=name,
    repository_path=decl['repository_path'],declaration_line=decl['start_line'],source_clause_count=r['source_clause_count'],
    prepared_il_clause_count=r['prepared_il_clause_count'],manual_source_review='all_original_clauses_read',
    scope='verdict_blind_pre_review_not_final_noYES_MAYBE_diagnosis'))
 for clause in representative['source_clauses']:
  reg=region(clause['location']);body=re.sub(r'^\s*def\s+\$[A-Za-z_][A-Za-z0-9_\']*','def',reg['text'],count=1)
  callees=set(re.findall(r'\$[A-Za-z_][A-Za-z0-9_\']*',body))
  callees.update(re.findall(r'--\s*(?:\(\s*)?([A-Z][A-Za-z0-9_]*)\s*:',body))
  calls.update(callees)
  item=dict(index=clause['source_clause_index'],rule_label=clause['rule_label'],**reg,
    source_read=True,syntactic_calls=sorted(callees),direct_self_call=name in callees,
    interpretation='The manual declaration note applies to this individually preserved clause; syntactic calls are an index, not a semantic proof.')
  clauses.append(item)
  clause_coverage.append(dict(declaration_id=group_id,original_symbol=name,index=item['index'],rule_label=item['rule_label'],
    repository_path=decl['repository_path'],start_line=reg['start_line'],end_line=reg['end_line'],read=True,
    direct_self_call=name in callees,calls=' '.join(sorted(callees))))
  edges += [dict(caller=name,callee=c,repository_path=decl['repository_path'],start_line=reg['start_line'],end_line=reg['end_line'],
    declaration_id=group_id,clause_index=item['index']) for c in sorted(callees)]
 declarations.append(dict(id=group_id,original_symbol=name,roots=[r['root'] for r in rs],root_count=len(rs),
  source_file=str(path),repository_path=decl['repository_path'],source_file_sha256=files[str(path)]['sha256'],
  declaration=dregion,source_clause_count=len(clauses),clauses=clauses,syntactic_calls=sorted(calls),
  direct_self_recursion=name in calls,review_status='all_declaration_and_clause_regions_read',
  manual_observation=notes[name]))
assert len(clause_coverage)==524
# Syntactic SCCs restricted to this review population. Higher-order actual getters
# and scope-external helper bodies are explicitly outside this graph's guarantee.
names={d['original_symbol'] for d in declarations};graph={d['original_symbol']:set(d['syntactic_calls'])&names for d in declarations}
seen={};low={};stack=[];on=set();sccs=[]
def visit(v):
 seen[v]=low[v]=len(seen);stack.append(v);on.add(v)
 for w in sorted(graph[v]):
  if w not in seen:visit(w);low[v]=min(low[v],low[w])
  elif w in on:low[v]=min(low[v],seen[w])
 if low[v]==seen[v]:
  component=[]
  while True:
   w=stack.pop();on.remove(w);component.append(w)
   if w==v:break
  if len(component)>1 or v in graph[v]:sccs.append(sorted(component))
for v in sorted(graph):
 if v not in seen:visit(v)
write('declarations.json',declarations);write('root-coverage.json',root_coverage);write('call-edges.json',edges)
for name,table in [('root-coverage.tsv',root_coverage),('clause-coverage.tsv',clause_coverage)]:
 with (OUT/name).open('w') as stream:
  writer=csv.DictWriter(stream,fieldnames=list(table[0]),delimiter='\t');writer.writeheader();writer.writerows(table)
with (OUT/'declaration-review.tsv').open('w') as stream:
 fields=['id','original_symbol','repository_path','declaration_line','root_count','clause_count','roots',*next(iter(notes.values())).keys()]
 writer=csv.DictWriter(stream,fieldnames=fields,delimiter='\t');writer.writeheader()
 for d in declarations:
  writer.writerow(dict(id=d['id'],original_symbol=d['original_symbol'],repository_path=d['repository_path'],
    declaration_line=d['declaration']['start_line'],root_count=d['root_count'],clause_count=d['source_clause_count'],roots=' '.join(d['roots']),**d['manual_observation']))
with (OUT/'source-excerpts.txt').open('w') as stream:
 for d in declarations:
  stream.write(f"\n{d['id']} {d['original_symbol']} | {d['repository_path']} | roots={','.join(d['roots'])}\n")
  for label,reg in [('declaration',d['declaration']),*[(f"clause {c['index']} {c['rule_label']}",c) for c in d['clauses']]]:
   stream.write(label+'\n')
   for offset,line in enumerate(reg['text'].splitlines()):stream.write(f"{reg['start_line']+offset}: {line}\n")
summary=dict(reviewed_at_kst=datetime.datetime.now(datetime.timezone(datetime.timedelta(hours=9))).isoformat(),source_commit=data['source_commit'],
 source_map_sha256=sha(MAP),manual_notes_sha256=sha(OUT/'manual-notes.json'),cpu_affinity=sorted(os.sched_getaffinity(0)),
 roots=len(rows),declarations=len(groups),source_clauses=len(clause_coverage),source_files=len(files),unique_source_lines=sum(map(len,unique_lines.values())),
 root_kind_counts=dict(collections.Counter(r['kind'] for r in rows)),
 roots_by_directory=dict(collections.Counter('2-static-runtime' if '/2-static-runtime/' in r['source_declaration']['repository_path'] else '4-p4-ir' for r in rows)),
 grouped_specializations=[dict(declaration=d['original_symbol'],roots=d['roots']) for d in declarations if d['root_count']>1],
 source_integrity=[{k:v for k,v in f.items() if k!='lines'} for f in files.values()],
 syntactic_recursive_sccs=sorted(sccs),
 completion=dict(source_declarations_and_all_clauses_read=True,root_coverage_complete=True,finite_witnesses_newly_constructed=0,
  newly_proved_nontermination_or_nonconfluence=0,solver_verdicts_consulted_for_this_review=False,final_no_yes_with_maybe_diagnosis_complete=False),
 limitations=['This is a verdict-blind source review of exactly the two requested directories.',
 'Progress measures are manual local arguments for finite well-typed source structures, not a formal termination certificate for unsorted exported TRSs.',
 'Syntactic overlaps are observations only. No new nontermination or nonconfluence is claimed without a finite validated witness.',
 'Scope-external helpers and higher-order getter bodies outside these directories remain separate obligations.',
 'The graph is a syntactic index restricted to reviewed declarations; it is not a complete instantiated semantic call graph.',
 'The eventual noYES+MAYBE population must be joined with this coverage and diagnosed after the measurement.'])
write('coverage-summary.json',summary)
for f in files.values():assert sha(Path(f['path']))==f['sha256']
assert sha(MAP)==summary['source_map_sha256']
print(json.dumps({k:summary[k] for k in ('roots','declarations','source_clauses','source_files','unique_source_lines','root_kind_counts','roots_by_directory','syntactic_recursive_sccs')},ensure_ascii=False,indent=2))
