#!/usr/bin/env python3
"""Replay unchanged source rules in reduced dependency harnesses, sequentially."""
import datetime
import hashlib
import json
import os
from pathlib import Path
import subprocess
import tempfile
from zoneinfo import ZoneInfo

DEST = Path(__file__).resolve().parent
ROOT = DEST.parents[2]
PROBES = DEST / "runtime-probes"
RUNNER = ROOT / "docs/research/2026-12-06-termination-diagnosis/interp_probe.ml"
ENV = {**os.environ, "TZ": "Asia/Seoul",
       "PATH": "/root/.opam/spectecx/bin:" + os.environ["PATH"]}
identity = json.loads((RUNNER.parent / "interpreter-identity.json").read_text())
for filename, expected_hash in identity["interpreter_dependencies"].items():
    assert hashlib.sha256(Path(filename).read_bytes()).hexdigest() == expected_hash
provenance = json.loads((PROBES / "provenance.json").read_text())
for fixture in provenance["fixtures"]:
    lines = (ROOT / fixture["source"]).read_bytes().splitlines(keepends=True)
    start, end = fixture["lines"]
    rule = b"".join(lines[start - 1:end])
    assert hashlib.sha256(rule).hexdigest() == fixture["rule_sha256"]
    assert rule in (PROBES / fixture["fixture"]).read_bytes()

cases = [("union-invalid", "false", "true"), ("union-valid", "true", "false"),
         ("pop-front", "0", "2"), ("lvalue-state", "1", "0")]
results = []
with tempfile.TemporaryDirectory(prefix="spectec-maybe-runtime-") as directory:
    work = Path(directory)
    (work / "interp_probe.ml").write_bytes(RUNNER.read_bytes())
    build = subprocess.run([
        "ocamlfind", "ocamlopt", "-package", "spectec,spectec.interp", "-linkpkg",
        "-o", "probe", "interp_probe.ml",
    ], cwd=work, env=ENV, capture_output=True, text=True, timeout=60)
    assert build.returncode == 0, build.stderr
    for name, expected, witnessed in cases:
        result = subprocess.run([str(work / "probe"), str(PROBES / (name + ".spectec"))],
                                env=ENV, capture_output=True, text=True, timeout=10)
        (PROBES / (name + ".log")).write_text(result.stdout + result.stderr)
        actual = result.stdout.strip().splitlines()[-1].strip()
        assert (result.returncode, actual) == (0, witnessed), (name, result)
        results.append({"case": name, "expected": expected, "actual": actual,
                        "exit": result.returncode, "stdout": result.stdout,
                        "stderr": result.stderr})
record = {
    "checked_at_kst": datetime.datetime.now(ZoneInfo("Asia/Seoul")).isoformat(timespec="seconds"),
    "runner_source": str(RUNNER.relative_to(ROOT)),
    "runner_source_sha256": hashlib.sha256(RUNNER.read_bytes()).hexdigest(),
    "interpreter_identity": "docs/research/2026-12-06-termination-diagnosis/interpreter-identity.json",
    "scope": "Unchanged frozen Call_eval/Lvalue_eval clauses with reduced types and dependency stubs. See provenance.json and fixture comments. No full P4 execution or solver rerun.",
    "results": results,
}
(PROBES / "results.json").write_text(json.dumps(record, indent=2) + "\n")
print("Replayed 4 runtime rule witnesses; all original rule hashes verified.")
