#!/bin/bash
set -uo pipefail
cd /root/spectec-core
out=paper/evidence/2026-12-15-builtin-rule-contract-review/numeric
opam exec --switch=spectecx -- env OCAMLPATH=/root/spectec-core/_build/install/default/lib ocamlfind ocamlopt -linkpkg -package spectec,spectec-target-p4.builtins -o "$out/probe.exe" "$out/probe.ml" > "$out/build.log" 2>&1
rc=$?
printf '%s\n' "$rc" > "$out/build.status"
if [ "$rc" != 0 ]; then exit "$rc"; fi
"$out/probe.exe" > "$out/observations.tsv" 2> "$out/run.log"
rc=$?
printf '%s\n' "$rc" > "$out/run.status"
exit "$rc"
