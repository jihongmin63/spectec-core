#!/usr/bin/env python3
"""Reconcile individual source closures with frozen measurement groups."""

import json
from collections import Counter, defaultdict
from pathlib import Path

HERE = Path(__file__).resolve().parent
PRIOR = HERE.parents[1] / "2026-12-15-confluence-unknown-reanalysis"
SIX = ["sum-int", "min-int", "split-text", "sort-", "int-to-bits-unsigned", "int-to-bits-signed"]
FIFTEEN = SIX + ["max-int", "text-to-int", "bits-to-int-unsigned", "bits-to-int-signed", "bitacc-replace", "init-objectState", "init-archState", "eval-extern-function-call", "eval-extern-method-call"]
VERDICTS = {r["representative"]: r["verdict"] for r in json.loads((PRIOR / "combined-group-results.json").read_text())}


def aggregate(name, stems):
    individual = {stem: json.loads((HERE / f"{stem}-impact.json").read_text()) for stem in stems}
    by_symbol = defaultdict(list)
    for stem, impact in individual.items():
        for row in impact["roots"]:
            by_symbol[row["symbol"]].append((impact["target"], row))
    roots = []
    for symbol, hits in sorted(by_symbol.items()):
        shortest = min((row for _, row in hits), key=lambda x: (x["distance"], x["path"]))
        roots.append({
            "symbol": symbol,
            "measurement_symbol": shortest["measurement_symbol"],
            "kind": shortest["kind"],
            "dependency": "direct" if any(r["distance"] == 1 for _, r in hits) else "transitive",
            "targets": sorted(target for target, _ in hits),
            "shortest_path": shortest["path"],
            "termination_868": shortest["termination_868"],
            "confluence_868_member": shortest["confluence_868_member"],
            "confluence_representative": shortest["confluence_representative"],
            "confluence_verdict": shortest["confluence_verdict"],
            "source_audit_398_member": shortest["source_audit_398_member"],
            "source_audit_representative": shortest["source_audit_representative"],
            "source_audit_verdict": VERDICTS.get(shortest["source_audit_representative"]),
            "exclusion_reason": shortest["exclusion_reason"],
        })
    measured = [r for r in roots if r["termination_868"]]
    crc = {r["confluence_representative"]: r["confluence_verdict"] for r in measured}
    audit = {r["source_audit_representative"]: r["source_audit_verdict"] for r in measured if r["source_audit_398_member"]}
    result = {
        "target_set": name,
        "targets": sorted(x["target"] for x in individual.values()),
        "source_root_count": len(roots),
        "direct_root_count": sum(r["dependency"] == "direct" for r in roots),
        "transitive_root_count": sum(r["dependency"] == "transitive" for r in roots),
        "termination_868_member_count": len(measured),
        "termination_by_kind": dict(Counter(r["kind"] for r in measured)),
        "confluence_868_member_count": sum(r["confluence_868_member"] for r in roots),
        "confluence_766_representative_count": len(crc),
        "confluence_representatives": crc,
        "source_audit_398_member_count": sum(r["source_audit_398_member"] for r in roots),
        "source_audit_394_representative_count": len(audit),
        "source_audit_representatives": audit,
        "source_audit_true_representatives": sorted(rep for rep, verdict in audit.items() if verdict == "TRUE"),
        "exclusion_reasons": dict(Counter(r["exclusion_reason"] for r in roots if r["exclusion_reason"])),
        "roots": roots,
    }
    assert result["termination_868_member_count"] == result["confluence_868_member_count"]
    (HERE / f"{name}-union.json").write_text(json.dumps(result, indent=2, ensure_ascii=False) + "\n")
    print(name, {k: v for k, v in result.items() if k != "roots"})


if __name__ == "__main__":
    aggregate("missing-interpreter-6", SIX)
    aggregate("missing-analysis-rules-15", FIFTEEN)
