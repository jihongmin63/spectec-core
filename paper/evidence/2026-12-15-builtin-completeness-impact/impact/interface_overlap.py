#!/usr/bin/env python3
"""Prior source-audit verdict overlap for documented builtin interface gaps."""

import json
from pathlib import Path
from analyze import ROOT, reverse_closure, source_edges

HERE = Path(__file__).resolve().parent
PRIOR = ROOT / "paper/evidence/2026-12-15-confluence-unknown-reanalysis"
DATA = ROOT / "paper/data/evaluation-2026-12-15"

edges, _ = source_edges()
old = json.loads((PRIOR / "dependency-graph.json").read_text())
for caller, node in old["nodes"].items():
    for callee in node["calls"]:
        if not any(e["callee"] == callee for e in edges[caller]):
            edges[caller].append({"callee": callee, "source": "prior_dependency_graph"})
groups = json.loads((DATA / "confluence/groups.json").read_text())
member_to_rep = {member: rep for rep, members in groups.items() for member in members}
verdicts = {r["representative"]: r["verdict"] for r in json.loads((PRIOR / "combined-group-results.json").read_text())}
families = {
    "map_builtin_interface": ["$find_map", "$find_maps", "$add_map", "$adds_map", "$update_map"],
    "known_min_nat_mismatch": ["$min_nat"],
    "known_strip_invalid_input_mismatch": ["$strip_prefix", "$strip_suffix"],
}
result = {}
for family, builtins in families.items():
    roots = set()
    for builtin in builtins:
        distance, _, _ = reverse_closure(builtin, edges)
        roots.update(distance)
    roots.difference_update(builtins)
    reps = sorted({member_to_rep[s] for s in roots if s in member_to_rep and member_to_rep[s] in verdicts})
    result[family] = {
        "builtins": builtins,
        "source_root_count": len(roots),
        "source_audit_representatives": {rep: verdicts[rep] for rep in reps},
        "true_representatives": [rep for rep in reps if verdicts[rep] == "TRUE"],
    }
(HERE / "interface-overlap.json").write_text(json.dumps(result, indent=2) + "\n")
print({k: (v["source_root_count"], len(v["true_representatives"])) for k, v in result.items()})
