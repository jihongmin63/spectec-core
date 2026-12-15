#!/bin/bash
set -u
cd /root/spectec-core
root=paper/evidence/2026-12-15-confluence-unknown-reanalysis/batches/other/runtime
opam exec --switch=spectecx -- env OCAMLPATH=/root/spectec-core/_build/install/default/lib ocamlfind ocamlopt -linkpkg -package spectec,spectec.instrumentation,spectec-target-p4.builtins -o "$root/run.exe" "$root/run.ml" > "$root/build.log" 2>&1
build_status=$?
printf '%s\n' "$build_status" > "$root/build.status"
if [ "$build_status" -ne 0 ]; then exit "$build_status"; fi
for mode in IL SL; do
  for trial in 1 2; do
    "$root/run.exe" spectec/specs/p4 "$root/fresh.spectec" Audit_fresh "$mode" all false > "$root/fresh-$mode-$trial.log" 2>&1
    printf '%s\n' "$?" > "$root/fresh-$mode-$trial.status"
  done
done
