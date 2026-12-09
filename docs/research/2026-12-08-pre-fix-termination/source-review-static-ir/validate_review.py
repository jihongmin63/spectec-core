#!/usr/bin/env python3
"""Read-only coverage and integrity validation for the manually authored review."""
import collections
import csv
import datetime
import hashlib
import json
import os
from pathlib import Path

OUT = Path(__file__).resolve().parent
MAP = OUT.parent / "source-map" / "source-map.json"
def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()
def read(name):
    return json.loads((OUT / name).read_text())
def tsv(name):
    with (OUT / name).open() as stream:
        return list(csv.DictReader(stream, delimiter="\t"))

data = json.loads(MAP.read_text())
selected = [r for r in data["roots"] if any(
    "/" + folder + "/" in r["source_declaration"]["repository_path"]
    for folder in ("2-static-runtime", "4-p4-ir"))]
source_roots = {r["root"]: r for r in selected}
assert len(selected) == len(source_roots) == 145
summary = read("coverage-summary.json")
assert sha(MAP) == summary["source_map_sha256"]
assert data["source_commit"] == summary["source_commit"]
assert summary["cpu_affinity"] == [14, 15, 30, 31]
assert sorted(os.sched_getaffinity(0)) == [14, 15, 30, 31]
notes = read("manual-notes.json")
assert sha(OUT / "manual-notes.json") == summary["manual_notes_sha256"]
declarations = read("declarations.json")
by_id = {d["id"]: d for d in declarations}
assert len(declarations) == len(by_id) == len(notes) == 116
assert set(notes) == {d["original_symbol"] for d in declarations}
coverage = read("root-coverage.json")
assert len(coverage) == len({r["root"] for r in coverage}) == 145
assert {r["root"] for r in coverage} == set(source_roots)
assert collections.Counter(r for d in declarations for r in d["roots"]) == collections.Counter(source_roots.keys())
checked_files = {}
clause_keys = set()
unique_lines = collections.defaultdict(set)
for d in declarations:
    assert d["manual_observation"] == notes[d["original_symbol"]]
    assert set(d["manual_observation"]) == {"calls_and_recursion", "progress_measure", "boundary_cases", "overlap_observation", "followup"}
    assert all(isinstance(x, str) and x.strip() for x in d["manual_observation"].values())
    assert d["root_count"] == len(d["roots"])
    assert d["source_clause_count"] == len(d["clauses"])
    path = Path(d["source_file"])
    digest = sha(path)
    assert digest == d["source_file_sha256"]
    checked_files[str(path)] = digest
    lines = path.read_text().splitlines()
    for reg in [d["declaration"], *d["clauses"]]:
        a, b = reg["start_line"], reg["end_line"]
        assert 1 <= a <= b <= len(lines)
        assert reg["text"] == "\n".join(lines[a-1:b])
        unique_lines[str(path)].update(range(a, b+1))
    for c in d["clauses"]:
        assert c["source_read"] is True
        key = (d["id"], c["index"])
        assert key not in clause_keys
        clause_keys.add(key)
    for root in d["roots"]:
        original = source_roots[root]
        sd = original["source_declaration"]
        assert original["original_symbol"] == d["original_symbol"]
        assert sd["file"] == d["source_file"]
        assert sd["source_file_sha256"] == digest
        assert sd["repository_path"] == d["repository_path"]
        assert (sd["start_line"], sd["end_line"]) == (d["declaration"]["start_line"], d["declaration"]["end_line"])
        assert original["source_clause_count"] == len(d["clauses"])
        assert [(c["source_clause_index"], c["rule_label"], c["location"]["start_line"], c["location"]["end_line"]) for c in original["source_clauses"]] == [(c["index"], c["rule_label"], c["start_line"], c["end_line"]) for c in d["clauses"]]
for r in coverage:
    d = by_id[r["declaration_id"]]
    original = source_roots[r["root"]]
    assert r["root"] in d["roots"]
    assert r["source_clause_count"] == original["source_clause_count"]
    assert r["prepared_il_clause_count"] == original["prepared_il_clause_count"]
    assert r["manual_source_review"] == "all_original_clauses_read"
assert len(checked_files) == 17
assert len(clause_keys) == 524
assert sum(map(len, unique_lines.values())) == 1901
assert checked_files == {x["path"]: x["sha256"] for x in summary["source_integrity"]}
root_tsv = tsv("root-coverage.tsv")
assert len(root_tsv) == 145
assert {r["root"] for r in root_tsv} == set(source_roots)
clause_tsv = tsv("clause-coverage.tsv")
assert len(clause_tsv) == 524
assert {(r["declaration_id"], int(r["index"])) for r in clause_tsv} == clause_keys
assert all(r["read"] == "True" for r in clause_tsv)
review_tsv = tsv("declaration-review.tsv")
assert len(review_tsv) == 116
assert {r["id"] for r in review_tsv} == set(by_id)
observations = read("observations.json")
assert len(observations) == len({o["id"] for o in observations}) == 10
for o in observations:
    assert o["new_defect_claim"] is False
    assert set(o["roots"]) == {r for did in o["declaration_ids"] for r in by_id[did]["roots"]}
    for e in o["evidence"]:
        d = by_id[e["declaration_id"]]
        assert d["source_file"] == e["source_file"]
        assert e["original_symbol"] == d["original_symbol"]
        lines = Path(e["source_file"]).read_text().splitlines()
        assert e["text"] == "\n".join(lines[e["start_line"]-1:e["end_line"]])
completion = summary["completion"]
assert completion["solver_verdicts_consulted_for_this_review"] is False
assert completion["final_no_yes_with_maybe_diagnosis_complete"] is False
assert completion["newly_proved_nontermination_or_nonconfluence"] == 0
assert completion["finite_witnesses_newly_constructed"] == 0
artifact_manifest = OUT / "artifact-hashes.json"
artifact_count = None
if artifact_manifest.exists():
    manifest = json.loads(artifact_manifest.read_text())
    actual_names = {p.name for p in OUT.iterdir() if p.is_file() and p != artifact_manifest}
    assert set(manifest["files"]) == actual_names
    for name, digest in manifest["files"].items():
        assert sha(OUT / name) == digest, name
    assert manifest["source_map_sha256"] == sha(MAP)
    artifact_count = len(actual_names)
print(json.dumps(dict(
    validated_at_kst=datetime.datetime.now(datetime.timezone(datetime.timedelta(hours=9))).isoformat(),
    status="PASS", roots=145, declarations=116, clauses=524, source_files=17,
    unique_source_lines=1901, observations=10, cpu_affinity=sorted(os.sched_getaffinity(0)),
    source_map_sha256=sha(MAP), source_files_match_map=True,
    root_and_clause_coverage_exact=True, manual_note_coverage_exact=True,
    observations_match_original_lines=True, artifact_hashes_verified=artifact_count,
    caveat="Integrity and coverage checks do not independently establish the truth of the manual semantic observations."
), ensure_ascii=False, indent=2))
