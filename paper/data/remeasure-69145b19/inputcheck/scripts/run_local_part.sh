#!/bin/bash
# Local share of the 69145b19 remeasure, split with lambda10 (2026-12-11, user decision):
#   lambda10 measures termination part A (67 relations x 6 tools); this server, once the running
#   confluence sweep (confluence-direct-30m-20261210-155810) has ended, measures
#   1. confluence for all 112 changed symbols (68 slice groups, direct CRC, 1800 s), then
#   2. termination part B (45 symbols x 6 tools, split/part-b-local-symbols.txt).
# The confluence source is source-112-unstarted/, a prepared but never started 112-symbol
# termination run (binary, spec, symbol list, slot policy only).
#
# Ends without starting anything if <S>/stop.request exists or the confluence sweep ends as
# `stopped`; stops before termination part B if the confluence remeasure ends as `stopped`.
set -u
export TZ=Asia/Seoul
SRC=${SRC:-/root/spectec-core/sweeps/confluence-direct-30m-20261210-155810}
S=${S:-/root/spectec-core/sweeps/remeasure-69145b19}
POLL=${POLL:-120}
H=$S/harness-d0171415
REPO=/root/spectec-core
BIN=$S/bin/spectec-69145b19
TOOLS=$REPO/spectec/tools
SOURCE112=$S/source-112-unstarted
STATUS=$S/WAITER-STATUS.txt
LOG=$S/waiter.log
log() { printf '[%s] %s\n' "$(date '+%FT%T%:z')" "$*" >> "$LOG"; }
status() { printf '69145b19 재측정 (이 서버 몫: 합류성 112/68그룹 → 종료성 B 45심볼)\n갱신: %s\n%s\n' "$(date '+%FT%T%:z')" "$*" > "$STATUS"; }
state_of() { python3 -c "import json;print(json.load(open('$1/progress.json'))['state'])" 2>/dev/null || echo unknown; }

log "local-part waiter start pid $$ (source $SRC)"
while true; do
  [ -e "$S/stop.request" ] && { log "stop.request present; not starting"; status '상태: stopped'; exit 1; }
  state=$(state_of "$SRC")
  done_n=$(python3 -c "import json;p=json.load(open('$SRC/progress.json'));print(f\"{p['completed']}/{p['total']}\")" 2>/dev/null || echo '?')
  if pgrep -f "$SRC/code/termination_full.py $SRC" > /dev/null; then alive=1; else alive=0; fi
  if [ "$alive" = 0 ]; then
    case $state in
      complete|deadline_reached|interrupted) log "source ended: $state ($done_n)"; break;;
      stopped) log "source stopped by operator ($done_n); not starting"; status '상태: not_started (confluence-direct stopped)'; exit 1;;
    esac
  fi
  status "상태: waiting
confluence-direct: $state ($done_n), supervisor $([ $alive = 1 ] && echo 실행 중 || echo 없음)
끝나면 합류성 재측정(68그룹)을 시작하고, 그다음 종료성 B(45심볼 x 6도구)를 시작한다."
  sleep "$POLL"
done
cd "$REPO" || exit 1

ts=$(date +%Y%m%d-%H%M%S)
C=$S/confluence-direct-30m-$ts
log "confluence remeasure $C (source $SOURCE112)"
status "상태: confluence
합류성: $C"
if [ "${DRY_RUN:-0}" = 1 ]; then
  nice -n 19 python3 -B "$S/scripts/run_confluence_now.py" "$C" --source "$SOURCE112" --harness "$H" --binary "$BIN" \
    --maude-bin "$TOOLS/maude/maude" --mfe-dir "$TOOLS/mfe" --no-start >> "$LOG" 2>&1 || { log "DRY_RUN confluence prepare failed"; exit 1; }
else
  python3 -B "$S/scripts/run_confluence_now.py" "$C" --source "$SOURCE112" --harness "$H" --binary "$BIN" \
    --maude-bin "$TOOLS/maude/maude" --mfe-dir "$TOOLS/mfe" \
    --note 'confluence-direct-30m-20261210-155810 종료 확인 후 자동 시작(원본: source-112-unstarted, 실행하지 않은 112심볼 종료성 준비본).' >> "$LOG" 2>&1
  rc=$?
  cstate=$(state_of "$C")
  log "confluence remeasure ended: rc $rc, state $cstate"
  case $cstate in
    complete|deadline_reached|interrupted) ;;
    *) log "confluence state $cstate; not starting termination part B"; status "상태: stopped after confluence ($cstate)"; exit 1;;
  esac
fi
[ -e "$S/stop.request" ] && { log "stop.request present; not starting termination part B"; status '상태: stopped'; exit 1; }

ts=$(date +%Y%m%d-%H%M%S)
T=$S/termination-30m-part-b-$ts
log "prepare termination part B $T"
if ! nice -n 19 python3 -B "$S/scripts/prepare_termination.py" "$T" \
    --base-config "$REPO/paper/data/2026-12-06-134552/config.json" \
    --binary "$BIN" --spec-root "$S/spec-69145b19" \
    --symbols "$S/split/part-b-local-symbols.txt" --sizes "$S/list-symbols-69145b19.tsv" \
    --harness "$H" --tools-root "$TOOLS" --cwd "$REPO" \
    --java-home /usr/lib/jvm/java-25-openjdk-amd64 \
    --git-commit 69145b19c49bcc568cd380f514303f4c7a979edf \
    --harness-commit d01714158e8de41d5842ca291a163efb39a0b48d >> "$LOG" 2>&1; then
  log "prepare failed; not starting"; status '상태: prepare_failed (termination part B)'; exit 1
fi
if [ "${DRY_RUN:-0}" = 1 ]; then log "DRY_RUN: prepared $C and $T; nothing started"; exit 0; fi
status "상태: termination part B
합류성: $C ($(state_of "$C"))
종료성 B: $T"
log "exec termination part B supervisor"
exec python3 -B "$T/code/termination_full.py" "$T"
