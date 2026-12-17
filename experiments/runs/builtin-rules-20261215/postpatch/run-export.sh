#!/bin/bash
set -uo pipefail
cd /root/spectec-core
out=sweeps/builtin-rules-20261215/postpatch
"$out/bin/export-all" "$out/spec-order.txt" "$out/symbols.txt" "$out/slices" > "$out/export.tsv" 2> "$out/export.log"
rc=$?
printf '%s\n' "$rc" > "$out/export.status"
exit "$rc"
