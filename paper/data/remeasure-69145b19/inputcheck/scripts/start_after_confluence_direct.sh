#!/bin/bash
# Wait until the running confluence sweep (confluence-direct-30m-20261210-155810) has ended,
# then prepare and start the 69145b19 termination remeasure (112 symbols x 6 tools) on the
# same six CPU slots, and queue the confluence remeasure (confluence_launch.py start), which
# itself waits for the termination run to end before preparing slices and starting.
#
# Ends without starting anything if: <S>/stop.request exists, or the confluence sweep ends as
# `stopped` (an operator stop is not a hand-over of the slots).
set -u
export TZ=Asia/Seoul
SRC=${SRC:-/root/spectec-core/sweeps/confluence-direct-30m-20261210-155810}
S=${S:-/root/spectec-core/sweeps/remeasure-69145b19}
POLL=${POLL:-120}
H=$S/harness-d0171415
REPO=/root/spectec-core
BIN=$S/bin/spectec-69145b19
TOOLS=$REPO/spectec/tools
STATUS=$S/WAITER-STATUS.txt
LOG=$S/waiter.log
log() { printf '[%s] %s\n' "$(date '+%FT%T%:z')" "$*" >> "$LOG"; }

log "waiter start pid $$ (source $SRC)"
while true; do
  if [ -e "$S/stop.request" ]; then
    log "stop.request present; not starting"; printf '상태: stopped\n갱신: %s\n' "$(date '+%FT%T%:z')" > "$STATUS"; exit 1
  fi
  state=$(python3 -c "import json;print(json.load(open('$SRC/progress.json'))['state'])" 2>/dev/null || echo unknown)
  done_n=$(python3 -c "import json;p=json.load(open('$SRC/progress.json'));print(f\"{p['completed']}/{p['total']}\")" 2>/dev/null || echo '?')
  if pgrep -f "$SRC/code/termination_full.py $SRC" > /dev/null; then alive=1; else alive=0; fi
  if [ "$alive" = 0 ]; then
    case $state in
      complete|deadline_reached|interrupted) log "source ended: $state ($done_n)"; break;;
      stopped) log "source stopped by operator ($done_n); not starting"
               printf '상태: not_started (confluence-direct stopped)\n갱신: %s\n' "$(date '+%FT%T%:z')" > "$STATUS"; exit 1;;
    esac
  fi
  printf '69145b19 재측정 — 시작 대기\n갱신: %s\n상태: waiting\nconfluence-direct: %s (%s), supervisor %s\n끝나면(complete/deadline_reached/interrupted) 종료성 672작업을 시작하고 합류성 대기를 건다.\n' \
    "$(date '+%FT%T%:z')" "$state" "$done_n" "$([ $alive = 1 ] && echo 실행 중 || echo 없음)" > "$STATUS"
  sleep "$POLL"
done

ts=$(date +%Y%m%d-%H%M%S)
T=$S/termination-30m-$ts
C=$S/confluence-direct-30m-$ts
cd "$REPO" || exit 1
log "prepare termination run $T"
if ! nice -n 19 python3 -B "$S/scripts/prepare_termination.py" "$T" \
    --base-config "$REPO/paper/data/2026-12-06-134552/config.json" \
    --binary "$BIN" --spec-root "$S/spec-69145b19" \
    --symbols "$S/inputcheck/termination-symbols.txt" --sizes "$S/list-symbols-69145b19.tsv" \
    --harness "$H" --tools-root "$TOOLS" --cwd "$REPO" \
    --java-home /usr/lib/jvm/java-25-openjdk-amd64 \
    --git-commit 69145b19c49bcc568cd380f514303f4c7a979edf \
    --harness-commit d01714158e8de41d5842ca291a163efb39a0b48d >> "$LOG" 2>&1; then
  log "prepare failed; not starting"
  printf '상태: prepare_failed\n갱신: %s\n' "$(date '+%FT%T%:z')" > "$STATUS"; exit 1
fi
if [ "${DRY_RUN:-0}" = 1 ]; then log "DRY_RUN: prepared $T; would queue $C and exec $T/code/termination_full.py"; exit 0; fi
log "queue confluence run $C (waits for $T)"
# confluence_launch.py start reads <T>/progress.json on its first poll, so hand over only once
# the termination supervisor below is running and has published it (give up after an hour).
setsid nohup bash -c '
  T=$1; shift
  for _ in $(seq 360); do
    [ -e "$T/progress.json" ] && pgrep -f "$T/code/termination_full.py $T" > /dev/null && break
    sleep 10
  done
  exec "$@"' _ "$T" python3 -B "$H/confluence_launch.py" start "$C" --source "$T" --binary "$BIN" \
  --maude-bin "$TOOLS/maude/maude" --mfe-dir "$TOOLS/mfe" > "$S/confluence-waiter.log" 2>&1 < /dev/null &
log "confluence waiter pid $!"
printf '69145b19 재측정\n갱신: %s\n상태: started\n종료성: %s\n합류성(대기): %s\n' "$(date '+%FT%T%:z')" "$T" "$C" > "$STATUS"
log "exec termination supervisor"
exec python3 -B "$T/code/termination_full.py" "$T"
