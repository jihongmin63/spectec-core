#!/bin/bash
# usage: emit_one.sh KIND INDEX ; KIND in slice|trs. Emits one symbol with the pinned 69145b19 build.
set -u
kind=$1 idx=$2
here=/root/spectec-core/sweeps/remeasure-69145b19/inputcheck
bin=/root/spectec-core/sweeps/remeasure-69145b19/bin/spectec-69145b19
sym=$(sed -n "$((idx+1))p" "$here/termination-symbols.txt")
mapfile -t SPEC < "$here/spec-files.txt"
f=$here/out/$kind/$(printf '%03d' "$idx")
if [ "$kind" = slice ]; then
  "$bin" verify slice --color never --symbol "$sym" "${SPEC[@]}" > "$f.out" 2> "$f.err"
else
  "$bin" verify termination --color never --emit --symbol "$sym" "${SPEC[@]}" > "$f.out" 2> "$f.err"
fi
rc=$?
printf '%s\t%s\t%s\t%s\t%s\n' "$kind" "$idx" "$sym" "$rc" "$(sha256sum < "$f.out" | cut -d' ' -f1)" >> "$here/digests-$kind.tsv"
