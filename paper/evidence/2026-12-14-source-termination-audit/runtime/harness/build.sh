#!/bin/sh
set -eu
cd /root/spectec-core
exec opam exec --switch=spectecx -- env OCAMLPATH=/root/spectec-core/_build/install/default/lib ocamlfind ocamlopt -linkpkg -package spectec,spectec.instrumentation,spectec-target-p4.builtins -o paper/evidence/2026-12-14-source-termination-audit/runtime/harness/run.exe paper/evidence/2026-12-14-source-termination-audit/runtime/harness/run.ml
