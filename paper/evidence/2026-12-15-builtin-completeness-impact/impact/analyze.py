#!/usr/bin/env python3
"""Source reverse dependencies and published measurement intersections.

Reads only original P4 source and frozen evaluation artifacts.  The parser
recognizes indented rule heads; the older dependency graph misses these.
"""

import csv
import json
import re
import sys
from collections import Counter, defaultdict, deque
from pathlib import Path

ROOT = Path(__file__).resolve().parents[4]
SPEC = ROOT / "spectec/specs/p4"
DATA = ROOT / "paper/data/evaluation-2026-12-15"
OUT = Path(__file__).resolve().parent

# Rule/def headers may be indented inside a source section. A declaration
# terminates the preceding body; comments cannot introduce a body.
# A top-level `def` starts at column zero. Indented `def $callback)` tokens
# occur as higher-order formal parameters and must not become definitions.
HEAD = re.compile(r"^(?:\s*rule\s+([A-Za-z][\w']*)(?:/[^:]*)?:|def\s+(\$[A-Za-z_][\w']*))")
BOUNDARY = re.compile(r"^(?:\s*rule\s+|def\s+|dec\s+|builtin\s+dec\s+|relation\s+|syntax\s+|var\s+)")
FUNC = re.compile(r"\$[A-Za-z_][\w']*")
REL = re.compile(r"--\s*([A-Za-z][\w']*)\s*:")


def read_tsv(path):
    with path.open() as f:
        return list(csv.DictReader(f, delimiter="\t"))


def source_edges():
    edges = defaultdict(list)
    definitions = defaultdict(list)
    for path in sorted(SPEC.rglob("*.spectec")):
        lines = path.read_text().splitlines()
        active = None
        for i, raw in enumerate(lines, 1):
            # Source semicolon comments are not executable calls/premises.
            code = raw.split(";;", 1)[0]
            match = HEAD.match(code)
            if match:
                active = match.group(1) or match.group(2)
                definitions[active].append(f"{path.relative_to(ROOT)}:{i}")
            elif BOUNDARY.match(code):
                active = None
            if not active:
                continue
            # Ignore the head's own name; it is a definition, not recursion.
            body = code[match.end():] if match else code
            for callee in FUNC.findall(body):
                edges[active].append({"callee": callee, "source": f"{path.relative_to(ROOT)}:{i}", "form": "function"})
            for callee in REL.findall(body):
                edges[active].append({"callee": callee, "source": f"{path.relative_to(ROOT)}:{i}", "form": "labelled_relation"})
    return edges, definitions


def reverse_closure(target, edges):
    rev = defaultdict(list)
    for caller, es in edges.items():
        for e in es:
            rev[e["callee"]].append((caller, e))
    distance = {target: 0}
    paths = {target: [target]}
    witness = {}
    queue = deque([target])
    while queue:
        callee = queue.popleft()
        for caller, edge in sorted(rev[callee], key=lambda x: (x[0], x[1]["source"])):
            if caller in distance:
                continue
            distance[caller] = distance[callee] + 1
            paths[caller] = [caller] + paths[callee]
            witness[caller] = edge
            queue.append(caller)
    return distance, paths, witness


def main():
    edges, defs = source_edges()
    # The prior graph parses top-level function bodies, including higher-order
    # source syntax, but omitted indented rule heads. Retain all its edges and
    # add corrected source-derived edges; extra lexical edges overapproximate.
    prior = json.loads((ROOT / "paper/evidence/2026-12-15-confluence-unknown-reanalysis/dependency-graph.json").read_text())
    for caller, node in prior["nodes"].items():
        for callee in node["calls"]:
            if not any(e["callee"] == callee for e in edges[caller]):
                edges[caller].append({"callee": callee, "source": "prior_dependency_graph", "form": "prior_explicit"})
    term_rows = read_tsv(DATA / "termination/definitions.tsv")
    term_measured = {r["symbol"]: r for r in read_tsv(DATA / "confluence/definitions.tsv")}
    # The 868-symbol population is exactly confluence/definitions and a subset
    # of termination/definitions (the latter also carries 152 excluded rels).
    assert len(term_measured) == 868 and {r["symbol"] for r in term_rows} >= set(term_measured)
    crc_rows = read_tsv(DATA / "confluence/confluence.tsv")
    crc_groups = json.loads((DATA / "confluence/groups.json").read_text())
    crc_reps = {r["symbol"]: r for r in crc_rows}
    crc_members = {m: rep for rep in crc_reps for m in crc_groups[rep]}
    assert len(crc_reps) == 766 and len(crc_members) == 868
    audit_reps = {rep for rep, row in crc_reps.items() if row["verdict"] in ("YES", "MAYBE")}
    audit_members = {m: rep for m, rep in crc_members.items() if rep in audit_reps}
    assert len(audit_reps) == 394 and len(audit_members) == 398
    scope = json.loads((DATA / "inputs/evaluation-scope.json").read_text())
    excluded = {x: kind for kind, xs in scope["excluded_by_kind"].items() for x in xs}
    # The frozen scope stores ExternFunctionCall_eval_lctk among static roots,
    # but omits that root from excluded_by_kind: 54+97=151 vs 152 excluded
    # raw termination relations. Include every declared root in the reason map.
    for kind, xs in scope["roots"].items():
        for x in xs:
            excluded.setdefault(x, kind)
    kinds = {r["symbol"]: r["kind"] for r in term_rows}
    for target in (sys.argv[1:] or ["$sort_", "$min_nat"]):
      distance, paths, witness = reverse_closure(target, edges)
      result = []
      for sym in sorted(distance, key=lambda x: (distance[x], x)):
        if sym == target:
            continue
        measured_sym = sym.replace("'", "_prime")
        result.append({
            "symbol": sym,
            "measurement_symbol": measured_sym,
            "kind": kinds.get(measured_sym, "function" if sym.startswith("$") else "relation"),
            "distance": distance[sym],
            "dependency": "direct" if distance[sym] == 1 else "transitive",
            "path": paths[sym],
            "edge_source": witness[sym]["source"],
            "edge_form": witness[sym]["form"],
            "definition_refs": defs.get(sym, []),
            "termination_868": measured_sym in term_measured,
            "confluence_868_member": measured_sym in crc_members,
            "confluence_representative": crc_members.get(measured_sym),
            "confluence_verdict": crc_reps[crc_members[measured_sym]]["verdict"] if measured_sym in crc_members else None,
            "source_audit_398_member": measured_sym in audit_members,
            "source_audit_representative": audit_members.get(measured_sym),
            "exclusion_reason": ("evaluation_scope:" + excluded[sym]) if sym in excluded else ("not_in_868_population" if measured_sym not in term_measured else None),
        })
      impact = {
        "method": "all original p4 .spectec def/rule bodies, including indented rules; explicit $function tokens and labelled relation premises; then reverse transitive closure",
        "target": target,
        "source_root_count": len(result),
        "direct_count": sum(r["distance"] == 1 for r in result),
        "transitive_count": sum(r["distance"] > 1 for r in result),
        "termination_868_count": sum(r["termination_868"] for r in result),
        "termination_by_kind": dict(Counter(r["kind"] for r in result if r["termination_868"])),
        "confluence_868_member_count": sum(r["confluence_868_member"] for r in result),
        "confluence_766_representative_count": len({r["confluence_representative"] for r in result if r["confluence_representative"]}),
        "source_audit_398_member_count": sum(r["source_audit_398_member"] for r in result),
        "source_audit_394_representative_count": len({r["source_audit_representative"] for r in result if r["source_audit_representative"]}),
        "exclusion_reasons": dict(Counter(r["exclusion_reason"] for r in result if r["exclusion_reason"])),
        "roots": result,
      }
      slug=target.lstrip("$").replace("_", "-")
      (OUT / f"{slug}-impact.json").write_text(json.dumps(impact, indent=2, ensure_ascii=False) + "\n")
      print(json.dumps({k: v for k, v in impact.items() if k != "roots"}, indent=2))
      for r in result:
        print(r["symbol"], r["kind"], r["dependency"], "term" if r["termination_868"] else "excluded", "crc" if r["confluence_868_member"] else "no-crc", " -> ".join(r["path"]))


if __name__ == "__main__":
    main()
