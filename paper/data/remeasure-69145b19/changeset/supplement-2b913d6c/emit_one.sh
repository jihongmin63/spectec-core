#!/bin/bash
# 2b913d6c CLI: rewrite --ctrs --symbol (slice), termination --emit --symbol (TRS)
set -u
kind=$1 idx=$2
here=/work/runs/remeasure-69145b19/changeset
S=$here/supplement-2b913d6c
bin=/work/runs/remeasure-69145b19/bin/spectec-2b913d6c
sym=$(sed -n "$((idx+1))p" "$here/symbols.txt")
mapfile -t SPEC < "$here/spec-files.txt"
out=$S/out/$kind; mkdir -p "$out"; f=$(printf '%04d' "$idx")
if [ "$kind" = slice ]; then
  "$bin" rewrite --ctrs --symbol "$sym" "${SPEC[@]}" > "$out/$f.out" 2> "$out/$f.err"
else
  "$bin" termination --emit --symbol "$sym" "${SPEC[@]}" > "$out/$f.out" 2> "$out/$f.err"
fi
rc=$?
printf '2b913d6c\t%s\t%s\t%s\t%s\t%s\n' "$kind" "$idx" "$sym" "$rc" "$(sha256sum < "$out/$f.out" | cut -d' ' -f1)" >> "$S/digests-2b913d6c-$kind.tsv"
