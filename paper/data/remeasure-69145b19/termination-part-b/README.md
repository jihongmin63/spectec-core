# 종료성 재측정 Part B: 69145b19 분석 입력 변경 45정의 (관계 34 + 함수 11, 270작업)

- 시작: 2026-12-12T13:30:33+09:00 (KST) · 종료: 2026-12-13T23:37:28+09:00 · 상태 **complete** (270 / 270)
  - 69145b19 합류성 재측정(../confluence)이 끝난 직후 `../inputcheck/scripts/run_local_part.sh`가 자동으로 준비·시작했다.
- 서버: d8af7f18d0ae (Docker 컨테이너) · AMD Ryzen 9 9950X 16-Core Processor · 논리 코어 32 · 메모리 121 GiB (cgroup 상한 96 GiB) · Linux 6.17.0-41-generic
- 대상: 69145b19 분석 입력 변경 112정의 중 lambda10(Part A, 관계 67정의 402작업, ../termination-part-a)을 뺀 **45정의**(관계 34 + 함수 11) × 6도구 = **270작업**
- 69145b19 빌드 sha256: `37896221c80a6f084a59d2805379256cb04e307908c23cd456321dda332853c2` (../inputcheck)
- 하네스: eval/sweeps @ d0171415 고정 사본 (run/code/)
- 방법: solver 제한 1800초, 외부 제한 2400초, 6슬롯 × 논리 CPU 4개 (AProVE 동시 1개)

## 결과

| 도구 | 완료 | YES | NO | MAYBE | TIMEOUT | RESOURCE_LIMIT | ERROR |
|---|---:|---:|---:|---:|---:|---:|---:|
| aprove | 45 | 0 | 0 | 0 | 45 | 0 | 0 |
| natt | 45 | 0 | 0 | 0 | 45 | 0 | 0 |
| muterm | 45 | 0 | 0 | 0 | 45 | 0 | 0 |
| nti | 45 | 0 | 0 | 36 | 9 | 0 | 0 |
| mint | 45 | 0 | 0 | 0 | 43 | 2 | 0 |
| nattpp | 45 | 0 | 0 | 2 | 0 | 43 | 0 |
| 합계 | 270 | 0 | 0 | 38 | 187 | 45 | 0 |

## Part A + Part B 합본 비교 (../comparison-672-a67b6f90/)

- 112정의 × 6도구 = 672작업(Part A 402 + Part B 270)을 11/25 전수 측정(paper/data/2026-12-06-134552/termination.tsv, 원시 기록 기준)과 비교하면 **672 중 671 동일**, **1건 차이**다.
  - 차이 1건: `$chain_casts_recordTypeIR_default` × `natt` (`RESOURCE_LIMIT` → `TIMEOUT`, peak RSS > 32 GiB이므로 논문 32 GiB 보고 기준에서는 둘 다 `MEMORY_LIMIT`).
- YES/NO 변화는 0건이다.

## 파일 및 원출력

- `run/`: `collect_run_records.py`로 모은 실행 기록 (`config.json`, `manifest.json`, `progress.json`, `results.tsv`, `summary.tsv`, `resource-events.jsonl`, `worker-events.jsonl`, `jobs.jsonl`, `code/`, `slots/`, `RAW.txt`)
- 원출력(서버 보관): `/root/spectec-core/sweeps/remeasure-69145b19/termination-30m-part-b-20261212-133033` (복사 시점 `run/RAW.txt` 참조)
