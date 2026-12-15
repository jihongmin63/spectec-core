"""Compare CLI-installed P4 spec bytes with the frozen audit snapshot."""

import hashlib
import json
from pathlib import Path


HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[4]
FROZEN = ROOT / "sweeps/remeasure-69145b19/spec-69145b19"
INSTALLED = ROOT / "_build/install/default/share/spectec-target-p4/specs"
AUDIT = ROOT / "paper/evidence/2026-12-14-source-termination-audit/provenance-check.json"


def sha256(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


if __name__ == "__main__":
    checked = json.loads(AUDIT.read_text())["files"]
    expected = {item["file"]: item["measured_sha256"] for item in checked}
    frozen = {str(path.relative_to(FROZEN)): sha256(path) for path in FROZEN.rglob("*.spectec")}
    installed = {str(path.relative_to(INSTALLED)): sha256(path) for path in INSTALLED.rglob("*.spectec")}
    mismatches = [
        path for path in sorted(expected)
        if expected[path] != frozen.get(path) or expected[path] != installed.get(path)
    ]
    result = {
        "audit_measured_files": len(expected),
        "frozen_files": len(frozen),
        "installed_files": len(installed),
        "file_sets_equal": set(expected) == set(frozen) == set(installed),
        "sha256_mismatches": mismatches,
        "all_match": set(expected) == set(frozen) == set(installed) and not mismatches,
        "frozen_root": str(FROZEN),
        "installed_root": str(INSTALLED),
    }
    (HERE / "spec-provenance.json").write_text(json.dumps(result, indent=2) + "\n")
    print(json.dumps(result, indent=2))
    raise SystemExit(0 if result["all_match"] else 1)
