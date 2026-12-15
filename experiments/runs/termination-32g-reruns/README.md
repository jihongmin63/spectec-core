# 종료성 32 GiB 기준 미확정 14건 단독 재측정

- 시작: 2026-12-14T22:49:26+09:00 (KST) · 종료: 2026-12-15T02:57:49+09:00 · 상태 **complete** (14 / 14)
  - 합류성 재측정(`../confluence-matching-fix/confluence-direct-30m-20261213-extern-filtered`) 완료 직후 `start_after_confluence.sh`가 `run_14_jobs.py`를 시작했다.
- 서버: d8af7f18d0ae (Docker 컨테이너) · AMD Ryzen 9 9950X 16-Core Processor · 논리 코어 32 · 메모리 121 GiB (cgroup 상한 96 GiB) · Linux 6.17.0-41-generic
- 배경 및 대상:
  - 논문 보고 기준을 작업당 32 GiB peak RSS(`MEMORY_LIMIT`)로 통일할 때, 11/25 전수 측정의 미변경 908정의 가운데 `< 32 GiB`에서 호스트 메모리 감시로 조기 취소된 `RESOURCE_LIMIT` **10건**(`aprove` 2, `natt` 2, `muterm` 3, `mint` 3)과 `≤ 32 GiB`에서 `signal -8`로 끝난 `natt` `ERROR` **4건** = **총 14건**을 1슬롯(`[0, 1, 16, 17]`) 단독·작업당 32 GiB RSS 상한(`job_rss_limit_bytes = 32 GiB`)으로 다시 측정했다.
  - 14건 모두 extern 제외 평가 범위(868정의) 안에 속한다.

## 결과

| 구분 | 기존 기록 | 재측정 결과 |
|---|---|---|
| 조기 `RESOURCE_LIMIT` 10건 | `RESOURCE_LIMIT` 10 | `TIMEOUT` 7, `MAYBE` 1 (`natt` `$bin_satplus`, 30.3 GiB), `YES` 1 (`mint` `$find_overloaded_parameterListIR_of_parserApplyMethodTypeIR_parserApplyMethodTypeIR`, 0.91 GiB), `RESOURCE_LIMIT` 1 (`natt` `$specialize_typeDefIR`, 33.7 GiB) |
| `natt` `ERROR` 4건 | `ERROR` 4 | `RESOURCE_LIMIT` 4 (`$capture_avoiding` 32.3 GiB, `$chain_casts_sequenceTypeIR` 34.6 GiB, `$cast_op` 34.0 GiB, `$specialize_callableTypeDefIR` 34.1 GiB) |
| 합계 (14건) | `RESOURCE_LIMIT` 10, `ERROR` 4 | `YES` 1, `MAYBE` 1, `TIMEOUT` 7, `RESOURCE_LIMIT` 5 |

- 새로 `YES`가 된 `mint` 1건은 기존에 다른 도구가 이미 `YES`를 증명한 정의이므로 도구 합집합(Union `YES` 716/868)은 바뀌지 않는다.
- `natt` `ERROR` 4건이 모두 32 GiB 이상 RSS에서 `RESOURCE_LIMIT`(`MEMORY_LIMIT`)로 확정되어 평가 범위(868정의) 내 `ERROR`는 0건이 되었다.

## 파일 및 원출력

- `run-20261214-224926/`: `collect_run_records.py`로 모은 실행 기록 (`config.json`, `results.tsv`, `STATUS.txt`, `jobs.jsonl`, `code/`, `slots/`, `RAW.txt`)
- `run_14_jobs.py`, `start_after_confluence.sh`, `WAITER-STATUS.txt`, `waiter.log`, `waiter-launch.json`
- 원출력(서버 보관): `/root/spectec-core/sweeps/termination-32g-reruns/run-20261214-224926`
