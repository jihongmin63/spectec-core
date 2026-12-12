#!/bin/bash
# Confluence remeasure with the matching-condition fix (user decision 2026-12-12: after the
# termination part B run ends, on the six CPU slots).
#   Translator: 69145b19 + fix-69145b19.patch (to_mfe prints a binding condition as `t := s`),
#   frozen at bin/spectec (sha256 7b449bc4...).
#   Jobs: the 451 slice groups whose MFE feed that fix changes (feeddiff/feeds.tsv),
#   642 symbols, given through source-451-unstarted/ (prepared, never run).
# Starts only if part B ends complete, deadline_reached or interrupted. Ends without starting
# if part B ends stopped or <F>/stop.request exists.
set -u
export TZ=Asia/Seoul
F=${F:-/root/spectec-core/sweeps/confluence-matching-fix}
B=${B:-/root/spectec-core/sweeps/remeasure-69145b19/termination-30m-part-b-20261212-133033}
H=/root/spectec-core/sweeps/remeasure-69145b19/harness-d0171415
REPO=/root/spectec-core
TOOLS=$REPO/spectec/tools
POLL=${POLL:-120}
STATUS=$F/WAITER-STATUS.txt
LOG=$F/waiter.log
log() { printf '[%s] %s\n' "$(date '+%FT%T%:z')" "$*" >> "$LOG"; }
status() { printf 'MFE 합류성 재측정 (`:=` 수정 번역기, 451작업) 대기\n갱신: %s\n%s\n' "$(date '+%FT%T%:z')" "$*" > "$STATUS"; }
state_of() { python3 -c "import json;print(json.load(open('$1/progress.json'))['state'])" 2>/dev/null || echo unknown; }

log "waiter start pid $$ (part B $B)"
while true; do
  [ -e "$F/stop.request" ] && { log "stop.request present; not starting"; status '상태: stopped'; exit 1; }
  state=$(state_of "$B")
  done_n=$(python3 -c "import json;p=json.load(open('$B/progress.json'));print(f\"{p['completed']}/{p['total']}\")" 2>/dev/null || echo '?')
  if pgrep -f "$B/code/termination_full.py $B" > /dev/null; then alive=1; else alive=0; fi
  if [ "$alive" = 0 ]; then
    case $state in
      complete|deadline_reached|interrupted) log "part B ended: $state ($done_n)"; break;;
      stopped) log "part B stopped by operator ($done_n); not starting"; status '상태: not_started (part B stopped)'; exit 1;;
    esac
  fi
  status "상태: waiting
종료성 B: $state ($done_n), supervisor $([ $alive = 1 ] && echo 실행 중 || echo 없음)
끝나면 합류성 재측정(451작업, 6슬롯)을 시작한다. 취소: $F/stop.request"
  sleep "$POLL"
done
cd "$REPO" || exit 1
ts=$(date +%Y%m%d-%H%M%S)
C=$F/confluence-direct-30m-$ts
log "start confluence remeasure $C"
status "상태: confluence
합류성: $C"
python3 -B "$H/../scripts/run_confluence_now.py" "$C" --source "$F/source-451-unstarted" --harness "$H" \
  --binary "$F/bin/spectec" --maude-bin "$TOOLS/maude/maude" --mfe-dir "$TOOLS/mfe" \
  --note '종료성 B 종료 확인 후 자동 시작. 번역기 69145b19 + fix-69145b19.patch(바인딩 조건을 := 로 출력), 바뀐 451작업만.' >> "$LOG" 2>&1
rc=$?
log "confluence remeasure ended: rc $rc, state $(state_of "$C")"
status "상태: ended ($(state_of "$C"))
합류성: $C"
