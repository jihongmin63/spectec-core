# 30분 전수 측정 재시작

> 실행: `superpowers:executing-plans`로 현재 작업 공간에서 직접 수행. 커밋하지 않는다.

**Goal:** 고정된 P4 1,020개 심볼을 6개 도구로 즉시 본 측정하고 실제 결과 저장까지 확인한다.

**Architecture:** 기존 바이너리·명세·도구와 CPU 배정을 유지한다. 도구마다 독립 worker가 심볼 하나씩 새 CLI로 실행한다. 검사별 원본과 원자적 결과 JSON을 보존하고, 전체 메모리 부족 시 가장 큰 실행 하나만 중단하고 계속한다.

**Tech Stack:** Python 표준 라이브러리와 기존 `termination_monitor` / `termination_parallel_resources` 헬퍼.

**Spec:** 이번 대화의 “그냥 바로 전수조사 측정을 시작해주세요.” 및 30분·전체 1,020개·6개 도구 비교 요청.

## 제약과 결정

- 도구당 CPU 4개(물리 2개), 6개 큐 병렬, solver 제한 1,800초. relation 우선, 각 집단 내 크기순.
- 추가 사전 측정 없이 본 측정. 새 빈 결과 폴더 사용; 이전 기록을 합치지 않는다.
- 이전에 합의한 도구별 메모리 상한 없음 유지. 기존 전체 메모리 여유 기준 유지. 부족 시 관측 RSS가 가장 큰 현재 검사에 `RESOURCE_LIMIT`을 기록한다. 이는 MEMOUT 확정이나 solver 판정이 아니며, 비교 결과에서 별도 집계한다.
- 전처리 포함 검사 외부 제한 2,400초로 행 없는 영구 정체 방지. solver 자체 제한 1,800초와 구분한다.
- 새 실행 시작부터 7일 마감. 중단/미실행은 완료로 세지 않는다. KST 기록. 환경 메모리 부족이 외부 작업 탓이면 새 시작을 보류하고 상태를 계속 갱신한다.
- 새 파일만 추가하고 기존 미커밋 파일·실험은 변경하지 않는다. 기존 실행 계획의 in-place/no-commit 선택 유지.
- 사용자 즉시 실행 지시에 따라 추가 설계 승인과 표본 단계는 생략한다.

## 작업

- [x] `sweeps/test_termination_full.py`: 가짜 CLI로 실패 결과 뒤 진행, 특정 검사 취소 뒤 진행, 마감, 정지, 재개, worker 장애, 설정 변경, 미측정 분류를 검증하는 실패 테스트.
- [x] `sweeps/termination_full.py`: worker별 잠금·subreaper·CPU 고정, 개별 검사 결과, 중앙 자원 감시, KST 원자 상태 및 집계.
- [x] 신규 테스트와 기존 감독 테스트 실행, 독립 검토 및 중요한 문제 수정.
- [x] 새 스냅샷·manifest·빈 실행 폴더 준비, 6개 큐 시작, 실제 완료 행·진행 갱신·CPU 배정 확인.

## Review Focus

1. 자원 중단 요청이 다음 심볼을 잘못 취소하지 않도록 검사 ID를 비교한다.
2. 전역 중단·마감은 미완료 검사를 결과 수에 포함하지 않는다.
3. worker별 subreaper로 고아·종료 중 생성된 solver 자식을 정리한다. 외부 프로세스는 건드리지 않는다.
4. 도구 오류나 자원 부족 한 건이 다른 큐를 멈추지 않는다.
5. 설정·입력 변경 시 재개를 거부하고, 진행 파일에 실제 실행 심볼·마지막 결과·정지 상태를 표시한다.

## 실행 기록

- 환경 확인: 기존 cgroup은 읽기 전용. 도구별 hard memory cap을 적용할 수 없으며 기존 system watchdog 정책을 검사별 회복 방식으로 변경한다.
- 실제 측정 전에는 소형 가짜 CLI 테스트만 수행한다.
- 검증: 기존 31개 + 신규 9개 = 40개 통과(36.265초). 신규 기능 부재와 감독자 SIGKILL 시 자식 잔류를 각각 RED로 확인 후 GREEN. 독립 리뷰에서 Critical/Important 없음. SIGKILL 회귀를 추가해 worker가 부모 소실을 감지하면 미측정으로 정리하도록 보완했다.
- 시작: 2026-11-25 15:36:52 KST. 새 마감: 2026-12-02 15:36:52 KST. supervisor PID 4120488.
- 실행 폴더: `sweeps/termination-full-30m-20261125-153402/`. 고정 파일 243개 지문 검증. 6개 worker CPU 배정 확인, 15:37 초기 결과 35건 저장 확인. 이후 상태는 실행 폴더 `STATUS.txt`/`progress.json`이 정본이다.
- 중단(2026-11-27 08:14 KST, 2417/6120): nattpp `$cast_unary`(RSS 45GB)에 RESOURCE_LIMIT 취소를 보냈으나 `stop_children`의 SIGKILL 대기(약 1초) 안에 프로세스가 사라지지 않아 `RuntimeError('Child processes could not be stopped')`로 worker가 비정상 종료했고, supervisor가 이를 이유로 6개 큐를 모두 멈췄다. 같은 cgroup의 외부 작업(spec4pbt `coqc`)으로 메모리가 상한 근처였다.
- 재개(2026-11-28 21:41 KST, supervisor PID 3290181): `termination_monitor.stop_children`이 kill 후 최대 120초 동안 종료를 기다리도록 수정(판정 무관, 감독 테스트 17개 통과). 실행 폴더 사본도 같은 내용으로 바꾸고 manifest의 해당 항목 지문만 갱신(이전본 `manifest.before-resume-20261128.json`). 기존 결과는 그대로 두고 미완료 검사만 이어서 실행.
- worker 격리(2026-11-28 22시대 KST, supervisor PID 3309866): worker 하나가 비정상 종료(예외·SIGKILL)해도 supervisor가 전체를 멈추지 않게 수정. 그 worker의 고아 solver를 정리하고 30초 뒤 그 worker만 재시작(완료 결과는 건너뜀, 미완료 검사는 재시도). 새 결과 없이 연속 4번째 비정상 종료면 그 도구만 포기. worker 자신이 `stopped` 등 정상 정지 상태로 끝나면 재시작하지 않음. 기록은 `worker-events.jsonl`. 설정값은 `config.get` 기본값(`max_worker_restarts`=3, `restart_delay_seconds`=30)이라 config 지문은 그대로. 실패 테스트 3개 RED 확인 후 GREEN, 감독 테스트 42개 통과. 반영 위해 stop.request로 정상 정지(21:41부터 진행 중이던 6개 검사는 결과 없이 재시도) → `code/termination_full.py` 교체·manifest 해당 지문 갱신 → 재시작.
