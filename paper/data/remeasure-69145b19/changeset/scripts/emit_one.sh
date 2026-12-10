#!/bin/bash
# usage: emit_one.sh LABEL BINARY KIND INDEX ; KIND in slice|trs
set -u
label=$1 bin=$2 kind=$3 idx=$4
here=/work/runs/remeasure-69145b19/changeset
sym=$(sed -n "$((idx+1))p" "$here/symbols.txt")
mapfile -t SPEC < "$here/spec-files.txt"
out=$here/out/$label/$kind; mkdir -p "$out"
f=$(printf '%04d' "$idx")
if [ "$kind" = slice ]; then
  "$bin" verify slice --color never --symbol "$sym" "${SPEC[@]}" > "$out/$f.out" 2> "$out/$f.err"
else
  "$bin" verify termination --color never --emit --symbol "$sym" "${SPEC[@]}" > "$out/$f.out" 2> "$out/$f.err"
fi
rc=$?
printf '%s\t%s\t%s\t%s\t%s\t%s\n' "$label" "$kind" "$idx" "$sym" "$rc" "$(sha256sum < "$out/$f.out" | cut -d' ' -f1)" >> "$here/digests-$label-$kind.tsv"
