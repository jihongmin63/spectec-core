#!/usr/bin/env bash
# check_diff_p4.sh -- execution validation of the executable CTRS against the
# reference interpreter over the P4 compiler test corpus (p4_16_samples and
# p4_16_errors), as reported in paper/sections/validation.tex.
#
# Both engines run the same specification (spectec/specs/p4):
#   A  interpreter:     spectecx p4 typecheck --color never -p FILE
#   B  executable CTRS: spectecx rewrite run --p4 FILE ... (batched)
#   D  value match:     spectecx rewrite run --p4 FILE ... --check-p4, for the
#                       programs the interpreter accepts and Maude reduces
# and every program gets one joint record (joint.tsv) from which summary.json
# counts the validation table: interpreter successes, ordinary rejections, and
# unresolved interpreter outcomes (TIMEOUT, PARSE_ERROR, ERROR) kept apart --
# a timeout or a crash is never counted as a rejection. Status definitions:
# classify.py.
#
# Output goes to OUT_DIR (default sweeps/validation-<KST timestamp>, ignored by
# Git). Every phase is RESUMABLE: rerun with the same OUT_DIR to continue.
# Run alone: two concurrent Maude jobs can exhaust memory. Maude runs serially.
#
# Env knobs: OUT_DIR, ITIMEOUT (per-program limit for the interpreter and for
# per-program Maude retries, default 300 s; some valid programs need well over
# a minute), BATCH_TIMEOUT (whole-batch Maude limit, default 1800 s), CHUNK and
# RESCHUNK (programs per Maude batch in phases B and D), EXE (default
# ./spectecx, from `make exe`), BIN (binary recorded in summary.json).
set -u
REPO_ROOT=$(cd "$(dirname "$0")/../.." && pwd)
HERE="$REPO_ROOT/eval/validation"
cd "$REPO_ROOT"
export TZ=Asia/Seoul LC_ALL=C

EXE=${EXE:-$REPO_ROOT/spectecx}
BIN=${BIN:-$REPO_ROOT/_build/default/spectec/bin/main.exe}
INC=spectec/testdata/interp/p4/p4c/includes
SAMPLES=spectec/testdata/interp/p4/p4c/p4_16_samples
ERRORS=spectec/testdata/interp/p4/p4c/p4_16_errors
SPEC_ROOT=spectec/specs/p4
mapfile -t SPEC < <(find "$SPEC_ROOT" -name '*.spectec' | sort)
OUT_DIR=${OUT_DIR:-$REPO_ROOT/sweeps/validation-$(date +%Y%m%d-%H%M%S)}
ITIMEOUT=${ITIMEOUT:-300}
BATCH_TIMEOUT=${BATCH_TIMEOUT:-1800}
CHUNK=${CHUNK:-30}
RESCHUNK=${RESCHUNK:-20}
CLASSIFY=(python3 -B "$HERE/classify.py")

[ -x "$EXE" ] && [ "$(head -c 2 "$EXE")" = "#!" ] || { echo "build first: make exe" >&2; exit 1; }
[ -f "$BIN" ] || { echo "binary not found: $BIN" >&2; exit 1; }
mkdir -p "$OUT_DIR"
IPROG="$OUT_DIR/interp.tsv" MPROG="$OUT_DIR/maude.tsv" RESMATCH="$OUT_DIR/match.tsv"
CORPUS="$OUT_DIR/corpus.txt"
SCRATCH=$(mktemp -d)
trap 'rm -rf "$SCRATCH"' EXIT
touch "$IPROG" "$MPROG" "$RESMATCH"
cat <(ls "$SAMPLES"/*.p4) <(ls "$ERRORS"/*.p4) | sort -u > "$CORPUS"
total=$(wc -l < "$CORPUS")
echo "output: $OUT_DIR ($total programs)" >&2

fmt_dur() { local s=$1; printf '%dh %02dm %02ds' $((s/3600)) $((s%3600/60)) $((s%60)); }
recorded() { awk -F'\t' -v p="$2" '$2==p{ok=1} END{exit !ok}' "$1"; }
todo_of() { while IFS= read -r f; do recorded "$1" "$f" || echo "$f"; done; }
t_run0=$(date +%s)

# --- Phase A: interpreter statuses ---------------------------------------
echo "[A] interpreter (timeout ${ITIMEOUT}s) ..." >&2
tA0=$(date +%s)
while IFS= read -r f; do
  recorded "$IPROG" "$f" && continue
  ts=$(date +%s)
  timeout -k 10 "$ITIMEOUT" "$EXE" p4 typecheck --color never -p "$f" -i "$INC" > "$SCRATCH/a.out" 2>&1
  rc=$?
  printf '%s\t%s\t%d\n' "$("${CLASSIFY[@]}" interp "$rc" "$SCRATCH/a.out")" "$f" $(( $(date +%s) - ts )) >> "$IPROG"
done < "$CORPUS"
echo "[A] done [$(fmt_dur $(( $(date +%s) - tA0 )))]: $(cut -f1 "$IPROG" | sort | uniq -c | tr '\n' ' ')" >&2

# --- Phases B and D: batched Maude runs ----------------------------------
# One invocation per chunk (one module load), split per `=== file ===` block.
# A chunk that times out or whose output does not split cleanly is retried
# program by program under ITIMEOUT. Chunk wall time is spread over its
# programs so the per-program seconds still sum to the wall time.
run_one() {  # kind file extra-args...
  local kind=$1 f=$2 rc; shift 2
  timeout -k 10 "$ITIMEOUT" "$EXE" rewrite run --color never --p4 "$f" -i "$INC" --timeout 0 "$@" "${SPEC[@]}" \
    > "$SCRATCH/one.out" 2> "$SCRATCH/one.err"
  rc=$?
  "${CLASSIFY[@]}" "$kind" "$rc" "$SCRATCH/one.out" "$f"
}
run_chunk() {  # kind files... -- extra-args...
  local kind=$1 files=() extra=() args=() f rc out; shift
  while [ "$1" != -- ]; do files+=("$1"); shift; done; shift; extra=("$@")
  for f in "${files[@]}"; do args+=(--p4 "$f"); done
  timeout -k 10 "$BATCH_TIMEOUT" "$EXE" rewrite run --color never "${args[@]}" -i "$INC" --timeout 0 "${extra[@]}" \
    "${SPEC[@]}" > "$SCRATCH/chunk.out" 2> "$SCRATCH/chunk.err"
  rc=$?
  if out=$("${CLASSIFY[@]}" "$kind" "$rc" "$SCRATCH/chunk.out" "${files[@]}"); then
    printf '%s\n' "$out"
  else
    for f in "${files[@]}"; do run_one "$kind" "$f" "${extra[@]}"; done
  fi
}
phase() {  # label kind progress-tsv chunk-size todo-file extra-args...
  local label=$1 kind=$2 tsv=$3 size=$4 list=$5 todo i cs secs n base rem k per; shift 5
  mapfile -t todo < "$list"
  echo "[$label] ${#todo[@]} to run (chunks of $size) ..." >&2
  i=0
  while [ "$i" -lt "${#todo[@]}" ]; do
    local chunk=("${todo[@]:i:size}") statuses=()
    cs=$(date +%s)
    mapfile -t statuses < <(run_chunk "$kind" "${chunk[@]}" -- "$@")
    secs=$(( $(date +%s) - cs )); n=${#chunk[@]}
    if [ "${#statuses[@]}" -ne "$n" ]; then
      echo "  [$label] status count mismatch; chunk left for a rerun" >&2
    else
      base=$(( secs / n )); rem=$(( secs % n ))
      for k in "${!chunk[@]}"; do
        per=$base; [ "$k" -lt "$rem" ] && per=$(( base + 1 ))
        printf '%s\t%s\t%d\n' "${statuses[$k]}" "${chunk[$k]}" "$per"
      done >> "$tsv"
    fi
    i=$(( i + size ))
    echo "  [$label] $(( i < ${#todo[@]} ? i : ${#todo[@]} )) / ${#todo[@]} [+$(fmt_dur "$secs")]" >&2
  done
}

todo_of "$MPROG" < "$CORPUS" > "$SCRATCH/b.todo"
tB0=$(date +%s)
phase B maude "$MPROG" "$CHUNK" "$SCRATCH/b.todo"
echo "[B] done [$(fmt_dur $(( $(date +%s) - tB0 )))]: $(cut -f1 "$MPROG" | sort | uniq -c | tr '\n' ' ')" >&2

join -t$'\t' -1 2 -2 2 <(sort -t$'\t' -k2,2 "$IPROG") <(sort -t$'\t' -k2,2 "$MPROG") \
  | awk -F'\t' '$2=="PASS" && $4=="OK" { print $1 }' | sort | todo_of "$RESMATCH" > "$SCRATCH/d.todo"
tD0=$(date +%s)
phase D match "$RESMATCH" "$RESCHUNK" "$SCRATCH/d.todo" --check-p4
echo "[D] done [$(fmt_dur $(( $(date +%s) - tD0 )))]: $(cut -f1 "$RESMATCH" | sort | uniq -c | tr '\n' ' ')" >&2

# --- Joint record and table counts ---------------------------------------
settings=$(printf '{"itimeout": %s, "batch_timeout": %s, "chunk": %s, "reschunk": %s, "finished_at": "%s"}' \
  "$ITIMEOUT" "$BATCH_TIMEOUT" "$CHUNK" "$RESCHUNK" "$(date -Iseconds)")
"${CLASSIFY[@]}" summarize --out-dir "$OUT_DIR" --corpus "$CORPUS" --spec-root "$SPEC_ROOT" --binary "$BIN" \
  --git-commit "$(git -C "$REPO_ROOT" rev-parse HEAD)$(git -C "$REPO_ROOT" diff --quiet HEAD -- spectec || echo -dirty)" \
  --settings "$settings" > /dev/null
echo "joint record: $OUT_DIR/joint.tsv; counts: $OUT_DIR/summary.json [total $(fmt_dur $(( $(date +%s) - t_run0 )))]" >&2
