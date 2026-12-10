#!/usr/bin/env python3
"""Replay unchanged frozen arithmetic clauses with the installed IL interpreter.

This is a source-clause probe, not a rerun of the termination measurement
or a whole-program P4 execution. No source specification is patched.
"""
import datetime
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import tempfile
from zoneinfo import ZoneInfo

DEST = Path(__file__).resolve().parent
ROOT = DEST.parents[2]
PROBES = DEST / "probes"
OLD = ROOT / "docs/research/2026-12-06-termination-diagnosis"
SOURCE = ROOT / "sweeps/termination-full-30m-20261125-153402/spec/3-operations/3-operations.spectec"
NATIVE = ROOT / "spectec/targets/p4/builtins/numerics.ml"
RUNNER = OLD / "historical-numeric/numeric_interp_probe.ml"
ENV = {**os.environ, "TZ": "Asia/Seoul",
       "PATH": "/root/.opam/spectecx/bin:" + os.environ["PATH"]}
identity = json.loads((OLD / "interpreter-identity.json").read_text())
for filename, expected_hash in identity["interpreter_dependencies"].items():
    assert hashlib.sha256(Path(filename).read_bytes()).hexdigest() == expected_hash

cases = [
    ("div-high-exact", "$bin_div(8 W 254, 8 W 2)", "8 w 127", "8 w 255"),
    ("div-high", "$bin_div(8 W 255, 8 W 2)", "8 w 127", "assertion"),
    ("div-inexact", "$bin_div(8 W 127, 8 W 2)", "8 w 63", "assertion"),
    ("div-arbitrary-inexact", "$bin_div(D 127, D 2)", "d 63", "assertion"),
    ("div-control", "$bin_div(8 W 126, 8 W 2)", "8 w 63", "8 w 63"),
    ("mod-high", "$bin_mod(8 W 254, 8 W 128)", "8 w 126", "8 w 254"),
    ("mod-control", "$bin_mod(8 W 126, 8 W 2)", "8 w 0", "8 w 0"),
    ("shl-high", "$bin_shl(8 W 1, D 256)", "8 w 0", "8 w 1"),
    ("shl-control", "$bin_shl(8 W 1, D 2)", "8 w 4", "8 w 4"),
    ("shr-high", "$bin_shr(8 W 255, D 256)", "8 w 0", "8 w 255"),
    ("shr-control", "$bin_shr(8 W 255, D 2)", "8 w 63", "8 w 63"),
]
lines = SOURCE.read_text().splitlines(keepends=True)
starts = [i for i, line in enumerate(lines)
          if re.match(r"^(?:dec|def|rule|relation|syntax|var|builtin dec)\s", line)]
starts.append(len(lines))
chunks, spans = [], []
for start, end in zip(starts, starts[1:]):
    if re.match(r"^(?:dec|def) \$(?:bin_div|bin_mod|bin_shl|bin_shr)\(", lines[start]):
        chunks.append("".join(lines[start:end]))
        spans.append({"start_line": start + 1, "end_line": end})

prefix = """var n : nat
var w : nat
var i : int
syntax value = nat W int | nat S int | D int
builtin dec $pow2(nat) : int
builtin dec $int_to_bitstr(int, int) : int
builtin dec $bitstr_to_int(int, int) : int
builtin dec $shl(int, int) : int
builtin dec $shr(int, int) : int
builtin dec $shr_arith(int, int, int) : int
""" + "".join(chunks)
native = "module Builtins = Interp.Builtins\n" + NATIVE.read_text().split("(* dec $bneg(int) : int *)")[0]
native += """let builtins = let open Builtins in [
 "pow2", Define.T0.a1 Arg.nat pow2;
 "bitstr_to_int", Define.T0.a2 Arg.int Arg.int bitstr_to_int;
 "int_to_bitstr", Define.T0.a2 Arg.int Arg.int int_to_bitstr;
 "shl", Define.T0.a2 Arg.int Arg.int shl;
 "shr", Define.T0.a2 Arg.int Arg.int shr;
 "shr_arith", Define.T0.a3 Arg.int Arg.int Arg.int shr_arith;
]
"""
PROBES.mkdir(exist_ok=True)
results = []
with tempfile.TemporaryDirectory(prefix="spectec-maybe-numeric-") as directory:
    work = Path(directory)
    (work / "numeric_builtins.ml").write_text(native)
    (work / "numeric_interp_probe.ml").write_text(RUNNER.read_text())
    build = subprocess.run([
        "ocamlfind", "ocamlopt", "-package", "spectec,spectec.interp", "-linkpkg",
        "-o", "probe", "numeric_builtins.ml", "numeric_interp_probe.ml",
    ], cwd=work, env=ENV, capture_output=True, text=True, timeout=60)
    assert build.returncode == 0, build.stderr
    for name, expression, expected, witnessed in cases:
        path = PROBES / (name + ".spectec")
        path.write_text(prefix + "\nrelation Probe:\n  nat |- value\n  hint(input %0)\n"
                        + "rule Probe:\n  n |- " + expression + "\n")
        result = subprocess.run([str(work / "probe"), str(path)],
                                env=ENV, capture_output=True, text=True, timeout=10)
        (PROBES / (name + ".log")).write_text(result.stdout + result.stderr)
        observed = ("assertion" if "Assert_failure" in result.stderr
                    else result.stdout.strip().splitlines()[-1].strip())
        assert observed == witnessed, (name, observed, witnessed)
        assert result.returncode == (2 if witnessed == "assertion" else 0)
        results.append({"case": name, "input": expression, "expected": expected,
                        "observed": observed, "returncode": result.returncode,
                        "log": str((PROBES / (name + ".log")).relative_to(ROOT))})

record = {
    "generated_at": datetime.datetime.now(ZoneInfo("Asia/Seoul")).isoformat(timespec="seconds"),
    "source": str(SOURCE.relative_to(ROOT)),
    "source_sha256": hashlib.sha256(SOURCE.read_bytes()).hexdigest(),
    "verbatim_spans": spans,
    "interpreter_identity": str((OLD / "interpreter-identity.json").relative_to(ROOT)),
    "native_source": str(NATIVE.relative_to(ROOT)),
    "native_source_sha256": hashlib.sha256(NATIVE.read_bytes()).hexdigest(),
    "native_registration_change": "Extract unchanged native function bodies through int_to_bitstr; add installed-API Builtins alias and register only the six needed functions.",
    "limits": "Installed d5dd138 interpreter, unchanged extracted frozen clauses; no full P4 execution or checker rerun.",
    "results": results,
}
(PROBES / "numeric-replay.json").write_text(json.dumps(record, indent=2) + "\n")
print(f"Replayed {len(results)} cases: 7 defect witnesses and 4 controls.")
