#!/bin/bash
set -uo pipefail
cd /root/spectec-core
out=paper/evidence/2026-12-15-builtin-completeness-impact/interpreter
opam exec --switch=spectecx -- env OCAMLPATH=/root/spectec-core/_build/install/default/lib ocamlfind ocamlopt -linkpkg -package spectec,spectec.instrumentation,spectec-target-p4.builtins -o "$out/harness/inventory.exe" "$out/harness/inventory.ml" >"$out/logs/build.log" 2>&1
printf '%s\n' "$?" >"$out/logs/build.status"
if [ "$(cat "$out/logs/build.status")" != 0 ]; then exit 1; fi
"$out/harness/inventory.exe" spectec/specs/p4 >"$out/logs/inventory.tsv" 2>"$out/logs/run.log"
printf '%s\n' "$?" >"$out/logs/run.status"
