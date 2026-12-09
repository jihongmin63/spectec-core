#!/usr/bin/env python3
"""Materialize manually authored review notes; this does not perform source review."""
import collections, csv, datetime, hashlib, json, os, re
from pathlib import Path
OUT = Path(__file__).resolve().parent
MAP = OUT.parent / "source-map" / "source-map.json"
FILES = {"5.14.1-typing-control-table.spectec", "5.14.2-typing-control-declaration.spectec"}
def sha(p): return hashlib.sha256(p.read_bytes()).hexdigest()
def write(name, data): (OUT/name).write_text(json.dumps(data, ensure_ascii=False, indent=2)+"\n")
data=json.loads(MAP.read_text()); map_sha=sha(MAP)
selected=[r for r in data["roots"] if any(Path(c["location"]["repository_path"]).name in FILES and "/5-typing/" in c["location"]["repository_path"] for c in r["source_clauses"])]
assert len(selected)==31 and len({r["root"] for r in selected})==31
notes=json.loads((OUT/"manual-notes.json").read_text())
assert set(notes)=={r["original_symbol"] for r in selected}
groups=collections.defaultdict(list)
for r in selected:
 d=r["source_declaration"];groups[(d["file"],d["start_line"],r["original_symbol"])].append(r)
assert len(groups)==31
sources={};unique_lines=collections.defaultdict(set)
def region(loc):
 path=Path(loc["file"])
 assert loc.get("end_file",str(path))==str(path)
 if str(path) not in sources:
  sources[str(path)]=dict(path=str(path),repository_path=loc["repository_path"],sha256=sha(path),lines=path.read_text().splitlines())
 src=sources[str(path)];assert src["sha256"]==loc["source_file_sha256"]
 a,b=loc["start_line"],loc["end_line"]
 assert 1<=a<=b<=len(src["lines"])
 unique_lines[str(path)].update(range(a,b+1))
 return dict(source_file=str(path),repository_path=loc["repository_path"],source_file_sha256=src["sha256"],start_line=a,end_line=b,text="\n".join(src["lines"][a-1:b]))
decls=[];roots=[];clauses=[];edges=[]
for idx,((file,line,name),rs) in enumerate(sorted(groups.items()),1):
 did=f"B{idx:03}";r=rs[0];declaration=region(r["source_declaration"]);cs=[];all_calls=set()
 for c in r["source_clauses"]:
  reg=region(c["location"])
  body=re.sub(r"^\s*def\s+\$[A-Za-z_][A-Za-z0-9_']*", "def", reg["text"], count=1)
  calls=set(re.findall(r"\$[A-Za-z_][A-Za-z0-9_']*",body))
  calls.update(re.findall(r"--\s*(?:\(\s*)?([A-Z][A-Za-z0-9_]*)\s*:",body))
  item=dict(index=c["source_clause_index"],rule_label=c["rule_label"],**reg,source_read=True,syntactic_calls=sorted(calls),direct_self_call=name in calls)
  cs.append(item);all_calls.update(calls)
  clauses.append(dict(declaration_id=did,original_symbol=name,index=item["index"],rule_label=item["rule_label"],repository_path=reg["repository_path"],start_line=reg["start_line"],end_line=reg["end_line"],read=True,direct_self_call=name in calls,calls=" ".join(sorted(calls))))
  edges.extend(dict(caller=name,callee=x,declaration_id=did,clause_index=item["index"],repository_path=reg["repository_path"],start_line=reg["start_line"],end_line=reg["end_line"]) for x in sorted(calls))
 for rr in rs:
  assert rr["source_clause_count"]==len(cs)
  assert rr["source_clauses"]==r["source_clauses"]
  roots.append(dict(root=rr["root"],kind=rr["kind"],declaration_id=did,original_symbol=name,repository_path=declaration["repository_path"],declaration_line=line,source_clause_count=len(cs),prepared_il_clause_count=rr["prepared_il_clause_count"],manual_source_review="all_original_clauses_read",scope="verdict_blind_pre_review_not_final_noYES_MAYBE_diagnosis"))
 decls.append(dict(id=did,original_symbol=name,roots=[r["root"] for r in rs],root_count=len(rs),source_file=file,repository_path=declaration["repository_path"],source_file_sha256=declaration["source_file_sha256"],declaration=declaration,source_clause_count=len(cs),clauses=cs,syntactic_calls=sorted(all_calls),direct_self_recursion=name in all_calls,review_status="all_declaration_and_clause_regions_read",manual_observation=notes[name]))
assert len(clauses)==115
# Check the raw definition/rule starts as well, including repeated relation labels.
starts={(d["original_symbol"],c["source_file"],c["start_line"]) for d in decls for c in d["clauses"]}
raw=set()
for src in sources.values():
 for i,line in enumerate(src["lines"],1):
  m=re.match(r"^(?:def\s+(\$[A-Za-z_][A-Za-z0-9_']*)|rule\s+([A-Za-z_][A-Za-z0-9_]*)(?:/|:))",line)
  if m:
   name=m[1] or m[2]
   if name in notes: raw.add((name,src["path"],i))
assert raw==starts, (raw-starts,starts-raw)
names=set(notes);graph={d["original_symbol"]:set(d["syntactic_calls"])&names for d in decls}
seen={};low={};stack=[];on=set();sccs=[]
def visit(v):
 seen[v]=low[v]=len(seen);stack.append(v);on.add(v)
 for w in sorted(graph[v]):
  if w not in seen: visit(w);low[v]=min(low[v],low[w])
  elif w in on: low[v]=min(low[v],seen[w])
 if low[v]==seen[v]:
  comp=[]
  while True:
   w=stack.pop();on.remove(w);comp.append(w)
   if w==v:break
  if len(comp)>1 or v in graph[v]:sccs.append(sorted(comp))
for v in sorted(graph):
 if v not in seen:visit(v)
write("declarations.json",decls);write("root-coverage.json",roots);write("call-edges.json",edges)
for filename,rows in [("root-coverage.tsv",roots),("clause-coverage.tsv",clauses)]:
 with (OUT/filename).open("w") as f:
  w=csv.DictWriter(f,fieldnames=list(rows[0]),delimiter="\t");w.writeheader();w.writerows(rows)
with (OUT/"declaration-review.tsv").open("w") as f:
 fields=["id","original_symbol","repository_path","declaration_line","root_count","clause_count","roots",*next(iter(notes.values()))]
 w=csv.DictWriter(f,fieldnames=fields,delimiter="\t");w.writeheader()
 for d in decls:w.writerow(dict(id=d["id"],original_symbol=d["original_symbol"],repository_path=d["repository_path"],declaration_line=d["declaration"]["start_line"],root_count=d["root_count"],clause_count=d["source_clause_count"],roots=" ".join(d["roots"]),**d["manual_observation"]))
with (OUT/"source-excerpts.txt").open("w") as f:
 for d in decls:
  f.write(f"\n{d['id']} {d['original_symbol']} | roots={','.join(d['roots'])}\n")
  for label,reg in [("declaration",d["declaration"]),*[(f"clause {c['index']} {c['rule_label']}",c) for c in d["clauses"]]]:
   f.write(label+" | "+reg["repository_path"]+"\n")
   for offset,line in enumerate(reg["text"].splitlines()):f.write(f"{reg['start_line']+offset}: {line}\n")
candidates=[]
for d in decls:
 if d["manual_observation"]["overlap_observation"].startswith("마지막 (_) clause"):
  final=d["clauses"][-1];assert "(_)" in final["text"] and "otherwise" not in final["text"]
  candidates.append(dict(declaration_id=d["id"],original_symbol=d["original_symbol"],roots=d["roots"],classification="syntactic_overlap_candidate_only",fallback_clause=final,new_defect_claim=False,remaining_obligation=d["manual_observation"]["followup"]))
assert len(candidates)==2
write("wildcard-candidates.json",candidates)
summary=dict(reviewed_at_kst=datetime.datetime.now(datetime.timezone(datetime.timedelta(hours=9))).isoformat(),source_commit=data["source_commit"],source_map_sha256=map_sha,manual_notes_sha256=sha(OUT/"manual-notes.json"),cpu_affinity=sorted(os.sched_getaffinity(0)),roots=len(roots),declarations=len(decls),source_clauses=len(clauses),source_files=len(sources),unique_source_lines=sum(map(len,unique_lines.values())),selection="any source clause in either target file; all clauses of every selected root reviewed", complete_file_lines_read=sum(len(s["lines"]) for s in sources.values() if Path(s["path"]).name in FILES), files_fully_read=sorted(FILES), declaration_only_files=sorted({Path(s["path"]).name for s in sources.values()}-FILES),root_kind_counts=dict(collections.Counter(r["kind"] for r in roots)),roots_by_file=dict(collections.Counter(r["repository_path"] for r in roots)),grouped_specializations=[],source_integrity=[{k:v for k,v in s.items() if k!="lines"} for s in sources.values()],syntactic_recursive_sccs=sorted(sccs),raw_source_clause_start_coverage_exact=True,wildcard_overlap_candidate_declarations=2,completion=dict(source_declarations_and_all_clauses_read=True,root_coverage_complete=True,finite_witnesses_newly_constructed=0,newly_proved_nontermination_or_nonconfluence=0,solver_verdicts_consulted_for_this_review=False,final_no_yes_with_maybe_diagnosis_complete=False),limitations=["Verdict-blind manual source pre-review; not final noYES+MAYBE diagnosis.","Candidate progress measures concern finite well-typed source structures, not a formal termination certificate for exported unsorted TRSs.","Syntactic overlaps require dispatch/guard analysis and finite witnesses before any new nonconfluence claim.","External helper bodies remain separate obligations.","Syntactic call edges omit elaborated guards and generated helpers and are not a full semantic graph."])
write("coverage-summary.json",summary)
assert sha(MAP)==map_sha
for src in sources.values():assert sha(Path(src["path"]))==src["sha256"]
print(json.dumps({k:summary[k] for k in ("roots","declarations","source_clauses","source_files","unique_source_lines","complete_file_lines_read","root_kind_counts","syntactic_recursive_sccs")},ensure_ascii=False,indent=2))
