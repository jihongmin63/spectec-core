#!/bin/bash
set -uo pipefail
cd /root/spectec-core
out=paper/evidence/2026-12-15-confluence-unknown-reanalysis/batches/numeric
opam exec --switch=spectecx -- env OCAMLPATH=/root/spectec-core/_build/install/default/lib ocamlfind ocamlopt -linkpkg -package spectec,spectec.instrumentation,spectec-target-p4.builtins -o "$out/numeric-harness.exe" "$out/numeric-harness.ml" > "$out/build-harness.log" 2>&1
status=$?
printf '%s\n' "$status" > "$out/build-harness.exit"
exit "$status"
