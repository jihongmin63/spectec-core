# 성공 일치 측정 경로와 routing의 남은 제한

2026-12-08 KST. `new-rewrite`, 기준 HEAD `3fd2bc98be04cc66adcdc81541cc660db4792a9e`.

**준비된 export를 재사용하는 실행기를 추가하고 작은 성공3개 × 힌트 on/off를 독립 검증했다.** 최종 실행기의 후보 탐색 process는 약0.55초, 원 검증기를 더한 process wall 합은 약6.2초다. 첫 export는 별도 비용이다. routing/intType/issue47의30초 실행은 미해결이며 새 성공으로 세지 않는다. 커밋·전체 corpus 실행·공유 논문 수정은 하지 않았다.

증거·비용 표·재현 명령은 [측정 보고서](../../../_test/raw-cost-20261208-183756/MEASUREMENT_REPORT.md), 남은 배선·예산은 [최종 계획](../../../_test/raw-cost-20261208-183756/FINAL_EXPERIMENT_PLAN.md)에 있다. 이 기록은 이 파일의18:33 KST 검증 대기 상태와 이전 queued-validation 메모를 대체한다. [최종 검증](../../../_test/raw-cost-20261208-183756/final-validation.json)은 전체 rewrite 회귀 exit0,6개 MATCH_FOUND,3개 변조 거부를 기록한다.

## 실제 반영한 변경

기존 미커밋 guard probe/중복 상태 제거 변경은 보존했다. `Raw_guided`에는 두 가지를 추가했다.

1. 해당 head의 모든 producer가 무조건부일 때 root 규칙을 children보다 먼저 시도한다. `cat(cons(item,pending),nil)`이 tail 전체보다 먼저 cons를 노출할 수 있다. root가 막힌 뒤 child fallback은 유지한다. 안내 없음/빈 안내/막힌 root 회귀와 exact replay를 확인했다. 공정성이나 bounded 탐색의 일반 성공률 개선을 보장하지 않는다.
2. immutable term의 liveness memo만 physical key로 바꾸었다. 깊고 공통 prefix가 긴 항의 structural equality 비용을 피한다. rule matching/state dedup/증인 cache의 structural 의미는 유지한다. 동등하지만 별도 할당된 term은 다시 계산할 수 있고 cache 보유량은 RSS 한도로 관리한다.

[project_raw_guided.py](../../test/rewrite/project_raw_guided.py)는 기존 export의545MB provenance에서 proof rule을 원 순서로 손실 없이 추출한다. manifest digest를 확인하고 원 JSON line을 보존한다. projection은 wall1.076초/57.1MiB였다.

[raw_guided_bundle.ml](../../test/rewrite/raw_guided_bundle.ml)은 실제 `Rewrite.Raw_guided` 라이브러리로 실행한다. projection을 unravel한 ordered raw bytes/groups/proof IDs를 bundle과 대조하고 사용한 input/include/start/guide/rules/origins digest를 확인한다. CLI는 `raw_guided_bundle BUNDLE PROOF_JSONL on|off|hints SECONDS FRESH_OUTPUT`이다. 두 모드 모두 같은 guide를 읽고 선택에 쓰는지만 바꾼다.

worker는 P4 `tuple/2`의 ground/defined-head 부재로 후보를 찾으며 **UNVERIFIED_CANDIDATE**만 출력한다. 최종 성공은 원 `interp_guided_experiment replay-raw`의 규칙/시작항 재생성, 각 raw 단계, signature/정상형, decode, 원 interpreter 값 비교를 요구한다. 결과값이나 바인딩을 target 단계로 주입하지 않는다. raw 규칙·명세·번역은 바꾸지 않았다.

## 측정 범위

| 입력 | raw 단계 | 최종 후보 process wall | 독립 검증 wall | 결과 |
|---|---:|---:|---:|---|
| empty, on |25|0.550초|5.700초|MATCH_FOUND|
| typedef, on |126|0.548초|5.592초|MATCH_FOUND|
| action, on |185|0.560초|5.606초|MATCH_FOUND|

off도 같은3개 모두 성공했다. 작은 입력의 raw 탐색 자체는 on0.9–7.2ms, off0.2–2.9ms이며 힌트 성공률 개선 근거가 아니다. 첫 export/공통 준비를 뺀 값임을 명시한다. 약6.2초는 두 child wall 합이며 lock 대기·자원 사전 점검은 별도다.

routing 준비 재사용 **prototype**은30초 탐색 포함34.6초/1.27GiB에 끝났고 TIME_LIMIT이었다. 기존 전체 구성기는65.7초/10.99GiB였다. 보조 계산/accept 비용이 다른 worker 비교이며 힌트 효과나 cold end-to-end 개선율이 아니다. final library binary에서 routing30초를 다시 측정한 값은 아직 없다. 큰 입력 gate는 최종 계획에 남겼다.

intType의 실제 `$cast_unary` 경로는 `holds_Cast_impl(INT,INT) →* true`를 요구한다. 같은 exact raw rules의 unrestricted 직접 탐색은 이 **국소 항**에서601상태/2,401전이를0.152초에 COMPLETE로 소진했지만 true에 도달하지 못했다. 유일 정상형에 규칙 없는 `isStuckHead`가 남고13단계 trace replay를 확인했다. [증거](../../../_test/raw-cost-20261208-183756/processes/cast-local-exhaust/stdout.log). 이 국소 장애는 단순히 예산을 늘려 해결되지 않는다. 다른 프로그램 경로/후보 전체를 배제한 거부 증명은 아니다.

## 해석과 남은 의무

interpreter 성공 기록은 이미 후보·scope·위치 안내로 사용된다. routing에서는 raw 인자에 남은 `cat` 계산 때문에 source의 완성된 호출 인자와 digest가 달라 exact 안내가 끊겼다. 유일 head fallback 실험은30초에서 개선을 입증하지 못해 복원했다. wildcard probe-first 후보도 채택하지 않았다. 진단과 버린 실험은 새 `_test` 디렉터리에만 보존했다.

성공 도달 증인은 pairwise 존재 증인이다. 순수 Analysis sorted의 장벽까지 해결한3자 일치나 결과 유일성이 아니다. TIME_LIMIT/STATE_LIMIT/guided UNRESOLVED와 한 분기의 stuck은 전체 거부를 뜻하지 않는다. `visited`는 probe를 모두 포함한 총 작업량이 아니며 별도 probe 계측이 남아 있다.

전체 corpus에는 typed interpreter outcome, revision 공통 증거 저장·출력 한도, probe 비용, campaign 결과 목록 결속, 큰 입력 final worker 재검증이 필요하다. 현재 작은 성공 측정은 재현 가능하며 전체 실행은 별도 승인 전까지 시작하지 않는다. 보호 대상 논문3개와 stopped sweep의 stop.request는 hash가 동일하다.
