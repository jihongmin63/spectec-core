#!/bin/bash
set -uo pipefail
cd /root/spectec-core
b=paper/evidence/2026-12-15-confluence-unknown-reanalysis/batches/numeric
a=$b/review-probe-attempts
spec=sweeps/remeasure-69145b19/spec-69145b19
printf 'mode\texit\n' > "$a/priority-typed-status.tsv"
for mode in IL SL; do
  timeout 75s "$b/numeric-harness.exe" "$spec" "$a/priority-typed-wrapper.spectec" Audit_get_negative "$mode" all false get_tableEntryPriority > "$a/priority-typed-$mode.log" 2>&1
  printf '%s\t%s\n' "$mode" "$?" >> "$a/priority-typed-status.tsv"
done
