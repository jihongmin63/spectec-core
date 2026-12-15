#!/usr/bin/env bash
set -u
cd /root/spectec-core
out=paper/evidence/2026-12-15-confluence-unknown-reanalysis/batches/maps
mkdir -p "$out/logs"
opam exec --switch=spectecx -- env OCAMLPATH=/root/spectec-core/_build/install/default/lib ocamlfind ocamlopt -linkpkg -package spectec,spectec.instrumentation,spectec-target-p4.builtins -o "$out/harness/run.exe" "$out/harness/run.ml" >"$out/logs/build.log" 2>&1
build_status=$?
printf '%s\n' "$build_status" >"$out/logs/build.status"
if [ "$build_status" -ne 0 ]; then exit "$build_status"; fi
for mode in IL SL; do
  for wrapper in Maps_duplicate Maps_duplicate_reversed; do
    "$out/harness/run.exe" /root/spectec-core/spectec/specs/p4 "/root/spectec-core/$out/duplicate-map.spectec" "$wrapper" "$mode" all false >"$out/logs/$wrapper-$mode.log" 2>&1
    printf '%s\n' "$?" >"$out/logs/$wrapper-$mode.status"
  done
done
