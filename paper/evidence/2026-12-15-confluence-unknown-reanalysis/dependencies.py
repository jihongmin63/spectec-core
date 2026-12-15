"""Conservative syntactic call graph, not a completeness proof for implicit operators."""
import collections,hashlib,json,pathlib,re
R=pathlib.Path.cwd(); O=R/'paper/evidence/2026-12-15-confluence-unknown-reanalysis'; S=R/'spectec/specs/p4'
CALL=re.compile(r"\$[A-Za-z][A-Za-z0-9_']*")
HEAD=re.compile(r"^(def\s+(\$[A-Za-z][A-Za-z0-9_']*)|rule\s+([A-Za-z][A-Za-z0-9_']*))")
BOUND=re.compile(r'^(?:def |dec |builtin |syntax |rule |relation |;;)')
B=re.compile(r"^builtin\s+dec\s+(\$[A-Za-z][A-Za-z0-9_']*)")
REL=re.compile(r"--\s+(?:if\s+)?([A-Z][A-Za-z0-9_']*)\s*:")
nodes=collections.defaultdict(lambda:{'calls':set(),'clauses':[]});builtins={}; hashes=[]
for p in sorted(S.rglob('*.spectec')):
 lines=p.read_text().splitlines(); hashes.append({'path':str(p.relative_to(R)),'sha256':hashlib.sha256(p.read_bytes()).hexdigest()})
 for i,line in enumerate(lines):
  if m:=B.match(line):builtins[m[1]]=f'{p.relative_to(R)}:{i+1}'
  if not (m:=HEAD.match(line)):continue
  sym=m[2] or m[3];j=i+1
  while j<len(lines) and not BOUND.match(lines[j]):j+=1
  body='\n'.join(lines[i:j]); calls=set(CALL.findall(body[m.end():]))|set(REL.findall(body))
  # Self recursion is separately retained from the body after the head.
  if sym in set(CALL.findall('\n'.join(lines[i+1:j]))):calls.add(sym)
  nodes[sym]['calls'].update(calls);nodes[sym]['clauses'].append({'path':str(p.relative_to(R)),'start':i+1,'end':j,'text':body})
for n in nodes.values():n['calls']=sorted(n['calls'])
ts=json.loads((O/'targets.json').read_text()); allts=json.loads((R/'paper/evidence/2026-12-15-confluence-audit/targets.json').read_text())
def closure(t):
 roots=sorted({v['source_symbol'] for v in t['source_maps'].values()});todo=list(roots);seen=set();paths={s:[s] for s in roots}; bs={};missing=[]
 while todo:
  s=todo.pop()
  if s in seen:continue
  seen.add(s)
  if s in builtins:bs[s]=paths[s];continue
  if s not in nodes:missing.append(s);continue
  for c in nodes[s]['calls']:
   if c not in paths:paths[c]=paths[s]+[c]
   if c not in seen:todo.append(c)
 return {'representative':t['representative'],'source_roots':roots,'reachable_symbols':sorted(seen),'builtin_paths':bs,'unresolved_symbols':sorted(missing)}
rows=[closure(t) for t in ts]
def put(n,x):(O/n).write_text(json.dumps(x,indent=2)+'\n')
put('dependency-graph.json',{'scope':'Lexically explicit function calls and labelled relation premises; comments may overapproximate, implicit operators/dynamic dispatch and relation syntactic sugar require manual verification. Not alone a proof of closure.','nodes':dict(nodes),'builtins':builtins,'targets':rows})
put('all-group-dependencies.json',[closure(t) for t in allts])
put('source-hashes.json',hashes)
(O/'dependency-edges.tsv').write_text('caller\tcallee\n'+''.join(f'{s}\t{c}\n' for s,n in sorted(nodes.items()) for c in n['calls']))
print('nodes',len(nodes),'builtins',len(builtins),'target roots',len(rows),'unresolved',[(r['representative'],r['unresolved_symbols']) for r in rows if r['unresolved_symbols']])
