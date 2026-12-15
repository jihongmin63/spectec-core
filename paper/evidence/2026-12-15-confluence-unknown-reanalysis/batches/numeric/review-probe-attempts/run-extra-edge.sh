#!/bin/bash
set -uo pipefail
cd /root/spectec-core
out=paper/evidence/2026-12-15-confluence-unknown-reanalysis/batches/numeric
spec=sweeps/remeasure-69145b19/spec-69145b19
for mode in IL SL; do
  printf 'RUN satminus_s0 %s bin_satminus\n' "$mode"
  timeout 75s "$out/numeric-harness.exe" "$spec" "$out/edge-cases.spectec" Audit_satminus_s0 "$mode" all false bin_satminus > "$out/edge-logs/satminus_s0-$mode.log" 2>&1
  status=$?
  printf 'satminus_s0\t%s\tbin_satminus\t%s\n' "$mode" "$status" >> "$out/edge-status.tsv"
  printf 'EXIT satminus_s0 %s %s\n' "$mode" "$status"
done
for mode in IL SL; do
  printf 'RUN get_negative %s get_tableEntryPriority\n' "$mode"
  timeout 75s "$out/numeric-harness.exe" "$spec" "$out/edge-cases.spectec" Audit_get_negative "$mode" all false get_tableEntryPriority > "$out/edge-logs/get_negative-$mode.log" 2>&1
  status=$?
  printf 'get_negative\t%s\tget_tableEntryPriority\t%s\n' "$mode" "$status" >> "$out/edge-status.tsv"
  printf 'EXIT get_negative %s %s\n' "$mode" "$status"
done
