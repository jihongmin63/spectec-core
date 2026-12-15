#!/bin/bash
set -u
cd /root/spectec-core
root=paper/evidence/2026-12-15-confluence-unknown-reanalysis/batches/other/runtime
for mode in IL SL; do
  "$root/run.exe" spectec/specs/p4 "$root/sort.spectec" Audit_sort "$mode" all false > "$root/sort-$mode.log" 2>&1
  printf '%s\n' "$?" > "$root/sort-$mode.status"
done
