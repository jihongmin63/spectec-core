#!/usr/bin/env python3
"""Read-only integrity and coverage checks; does not prove manual semantic claims."""
import collections, csv, datetime, hashlib, json, os, re
from pathlib import Path
OUT=Path(__file__).resolve().parent
MAP=OUT.parent/"source-map/source-map.json"
TARGETS={"5.14.1-typing-control-table.spectec","5.14.2-typing-control-declaration.spectec"}
def sha(p):return hashlib.sha256(p.read_bytes()).hexdigest()
def read(name):return json.loads((OUT/name).read_text())
def tsv(name):
 with (OUT/name).open() as f:return list(csv.DictReader(f,delimiter="\t"))
data=json.loads(MAP.read_text())
selected=[r for r in data["roots"] if any(Path(c["location"]["file"]).name in TARGETS for c in r["source_clauses"])]
by_root={r["root"]:r for r in selected}
assert len(selected)==len(by_root)==31
summary=read("coverage-summary.json");notes=read("manual-notes.json");decls=read("declarations.json");coverage=read("root-coverage.json")
by_id={d["id"]:d for d in decls}
assert sha(MAP)==summary["source_map_sha256"]
assert data["source_commit"]==summary["source_commit"]
assert sha(OUT/"manual-notes.json")==summary["manual_notes_sha256"]
assert sorted(os.sched_getaffinity(0))==summary["cpu_affinity"]==[14,15,30,31]
assert len(decls)==len(by_id)==len(notes)==31
assert set(notes)=={d["original_symbol"] for d in decls}
assert collections.Counter(r for d in decls for r in d["roots"])==collections.Counter(by_root.keys())
assert len(coverage)==len({r["root"] for r in coverage})==31
assert {r["root"] for r in coverage}==set(by_root)
source_files={};unique_lines=collections.defaultdict(set);keys=set();mapped_starts=set()
def check_region(region,location):
 path=Path(location["file"]);digest=sha(path);source_files[str(path)]=digest
 assert region["source_file"]==str(path)
 assert digest==region["source_file_sha256"]==location["source_file_sha256"]
 assert region["repository_path"]==location["repository_path"]
 assert (region["start_line"],region["end_line"])==(location["start_line"],location["end_line"])
 a,b=region["start_line"],region["end_line"];lines=path.read_text().splitlines()
 assert region["text"]=="\n".join(lines[a-1:b])
 unique_lines[str(path)].update(range(a,b+1))
for d in decls:
 assert d["manual_observation"]==notes[d["original_symbol"]]
 assert set(d["manual_observation"])=={"calls_and_recursion","progress_measure","boundary_cases","overlap_observation","followup"}
 assert all(isinstance(v,str) and v.strip() for v in d["manual_observation"].values())
 assert d["root_count"]==len(d["roots"])
 original=by_root[d["roots"][0]]
 assert original["original_symbol"]==d["original_symbol"]
 check_region(d["declaration"],original["source_declaration"])
 assert d["source_file"]==original["source_declaration"]["file"]
 assert d["source_file_sha256"]==original["source_declaration"]["source_file_sha256"]
 assert d["source_clause_count"]==len(d["clauses"])==original["source_clause_count"]
 for c,mapped in zip(d["clauses"],original["source_clauses"],strict=True):
  assert c["index"]==mapped["source_clause_index"] and c["rule_label"]==mapped["rule_label"]
  assert c["source_read"] is True
  check_region(c,mapped["location"])
  assert Path(c["source_file"]).name in TARGETS
  key=(d["id"],c["index"]);assert key not in keys;keys.add(key)
  mapped_starts.add((d["original_symbol"],c["source_file"],c["start_line"]))
for r in coverage:
 d=by_id[r["declaration_id"]];original=by_root[r["root"]]
 assert r["root"] in d["roots"]
 assert r["source_clause_count"]==original["source_clause_count"]
 assert r["prepared_il_clause_count"]==original["prepared_il_clause_count"]
 assert r["manual_source_review"]=="all_original_clauses_read"
assert len(keys)==115
assert len(source_files)==3
assert source_files=={x["path"]:x["sha256"] for x in summary["source_integrity"]}
assert sum(map(len,unique_lines.values()))==931
assert summary["complete_file_lines_read"]==sum(len(Path(f).read_text().splitlines()) for f in source_files if Path(f).name in TARGETS)==1153
raw_starts=set()
for file in source_files:
 for i,line in enumerate(Path(file).read_text().splitlines(),1):
  match=re.match(r"^(?:def\s+(\$[A-Za-z_][A-Za-z0-9_']*)|rule\s+([A-Za-z_][A-Za-z0-9_]*)(?:/|:))",line)
  if match and (match[1] or match[2]) in notes:raw_starts.add((match[1] or match[2],file,i))
assert raw_starts==mapped_starts
rt=tsv("root-coverage.tsv");ct=tsv("clause-coverage.tsv");dt=tsv("declaration-review.tsv")
assert len(rt)==31 and {r["root"] for r in rt}==set(by_root)
assert len(ct)==115 and {(r["declaration_id"],int(r["index"])) for r in ct}==keys
assert all(r["read"]=="True" for r in ct)
assert len(dt)==31 and {r["id"] for r in dt}==set(by_id)
obs=read("observations.json");assert len(obs)==len({o["id"] for o in obs})==8
for o in obs:
 assert o["new_defect_claim"] is False
 assert set(o["roots"])=={r for did in o["declaration_ids"] for r in by_id[did]["roots"]}
 for e in o["evidence"]:
  d=by_id[e["declaration_id"]]
  assert e["source_file"] in {c["source_file"] for c in d["clauses"]}
  assert e["original_symbol"]==d["original_symbol"]
  lines=Path(e["source_file"]).read_text().splitlines()
  assert e["text"]=="\n".join(lines[e["start_line"]-1:e["end_line"]])
candidates=read("wildcard-candidates.json")
assert len(candidates)==len({c["declaration_id"] for c in candidates})==2
for c in candidates:
 assert c["fallback_clause"]==by_id[c["declaration_id"]]["clauses"][-1]
 assert c["new_defect_claim"] is False
 assert "(_)" in c["fallback_clause"]["text"] and "otherwise" not in c["fallback_clause"]["text"]
completion=summary["completion"]
assert completion["solver_verdicts_consulted_for_this_review"] is False
assert completion["final_no_yes_with_maybe_diagnosis_complete"] is False
assert completion["newly_proved_nontermination_or_nonconfluence"]==0
assert completion["finite_witnesses_newly_constructed"]==0
manifest_path=OUT/"artifact-hashes.json";artifact_count=None
if manifest_path.exists():
 manifest=json.loads(manifest_path.read_text())
 actual={p.name for p in OUT.iterdir() if p.is_file() and p!=manifest_path}
 assert set(manifest["files"])==actual
 for name,digest in manifest["files"].items():assert sha(OUT/name)==digest,name
 assert manifest["source_map_sha256"]==sha(MAP)
 artifact_count=len(actual)
print(json.dumps(dict(validated_at_kst=datetime.datetime.now(datetime.timezone(datetime.timedelta(hours=9))).isoformat(),status="PASS",roots=31,declarations=31,clauses=115,source_files=3,unique_source_lines=931,complete_target_file_lines_read=1153,observations=8,wildcard_candidates=2,cpu_affinity=sorted(os.sched_getaffinity(0)),source_map_sha256=sha(MAP),source_files_match_map=True,root_and_clause_coverage_exact=True,raw_source_clause_starts_match=True,each_clause_file_checked=True,observations_match_original_lines=True,artifact_hashes_verified=artifact_count,caveat="Integrity and coverage checks do not independently establish the truth of the manual semantic observations."),ensure_ascii=False,indent=2))
