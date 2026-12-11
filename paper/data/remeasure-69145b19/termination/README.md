# 종료성: 69145b19 변경 112심볼 × 6도구 (중지, 부분 결과)

- 시작: 2026-12-10T20:10:11+09:00 (KST) · **중지: 2026-12-11T10:04:52+09:00** (약 13시간 55분)
  - 사용자 요청으로 `stop.request`를 넣어 중지했다. 상태 `stopped`.
  - 원 서버에서 이어서 측정하기로 했다(../HANDOFF.md).
- 서버: d0b9b806ef52 (Docker 컨테이너) · AMD Ryzen 9 9950X 16-Core Processor · 논리 코어 32 · 메모리 121 GiB (MemTotal 127011464 kB) · Linux 6.17.0-41-generic
- 바이너리: 69145b19 빌드, sha256 `39914de4c71c562477eed0acfed1a04b308b181627f5d652f15c60fc52f71c60` (`bin/spectec` 사본도 같다)
- 변경 집합 크기: **112** (함수 11, 관계 101). 대상은 ../changeset/termination-symbols.txt
- 하네스: `eval/sweeps/termination_full.py` (new-rewrite-paper d0171415). CLI는 `verify termination`.
- 설정(config.json):
  - 논문 `paper/data/2026-12-06-134552/config.json`을 바탕으로 만들었다(scripts/prepare_termination.py).
  - 바꾼 것:
    - symbols: 112개, 논문 순서 유지
    - 경로: 명령, cwd, 환경 변수의 경로 값
    - deadline_epoch (7일), started_at, status_title
  - 나머지 키는 논문 값 그대로다:
    - 슬롯 6개 × 논리 CPU 4개, 측정 CPU [6,7,14,15,22,23,30,31]
    - memory_guard system_watchdog (host 8 GiB / cgroup 12 GiB 예약)
    - tool_slots aprove=1, max_job_restarts 3, queue_seed 20261130
    - timeout 1800초, 외부 제한 2400초
    - aprove·nti에 `JDK_JAVA_OPTIONS=-XX:ActiveProcessorCount=4`
  - CPU 토폴로지가 논문 config의 topology와 같음을 확인했다.
- 도구: aprove, natt, muterm, nti, mint, nattpp
  - 해시와 출처는 tools-sha256.txt, metadata-artifact-check.tsv, toolchain-notes.txt에 있다.
  - natt와 nti는 소스 빌드라서 논문 metadata.json의 해시와 다르다.

## 결과 (중지 시점, 171 / 672)

| 도구 | 기록 / 112 | 판정 | 남음 |
|---|---|---|---|
| aprove | 19 | TIMEOUT 19 | 93 |
| natt | 38 | TIMEOUT 38 | 74 |
| nattpp | 0 | – | 112 |
| muterm | 38 | TIMEOUT 38 | 74 |
| nti | 39 | MAYBE 39 | 73 |
| mint | 37 | TIMEOUT 37 | 75 |
| 합계 | **171** | TIMEOUT 132, MAYBE 39 (모두 미증명) | **501** |

- YES·NO 0, ERROR 0, DEGENERATE 0, HARNESS_TIMEOUT 0
- RESOURCE_LIMIT로 확정된 행: 0
- 기록된 171행은 모두 관계다. 함수 66쌍은 대기열 순서상 아직 차례가 오지 않았다.
- **논문 판정과 비교** (comparison-paper.tsv): 기록된 171쌍이 **171/171 같다**.
  - 논문에서 이 112심볼의 판정:
    - aprove TIMEOUT 112
    - natt TIMEOUT 111, RESOURCE_LIMIT 1
    - muterm TIMEOUT 112
    - nti MAYBE 101, TIMEOUT 11
    - mint TIMEOUT 110, RESOURCE_LIMIT 2
    - nattpp MAYBE 2, RESOURCE_LIMIT 110
  - 증명된 것은 없다.
- 남은 501쌍(remaining.tsv)에는 중지 시점의 시도 기록이 함께 있다.
  - 중지 때 돌던 6개 작업은 interrupted로 남았고 결과는 없다:
    - aprove `SelectCase_keyset_ok`
    - natt, nattpp, muterm, mint `BlockElementStmtList_ok`
    - mint `FuncDecl_ok`

### 메모리 감시 (resource-events.jsonl, worker-events.jsonl: 87건)
- **nattpp 중단 38건**:
  - 선점이 아닌 중단이다. 38개 심볼이 각 1회씩 첫 시도에서 중단됐다.
  - 시도 시간 835–988초, 최대 RSS 86.3–106.2 GiB (중앙값 99.3)
  - 정책상 3회를 더 재시도해야 RESOURCE_LIMIT로 확정된다. 중지 시점에는 확정된 것이 없다.
  - 논문에서는 이 110개가 중앙값 420초, 최대 RSS 중앙값 33.1 GiB(최대 48.6)에서 RESOURCE_LIMIT가 됐다.
  - 감시는 host에 남은 메모리를 기준으로 동작하므로, 이 차이는 서버 메모리 차이로 보인다(확인하지 않음).
- **선점 49건**: aprove 34, natt 9, nattpp 6
  - 더 큰 작업에 메모리를 내주느라 중단된 것이다. 재시도 횟수에 들어가지 않고 판정에도 영향이 없다.
  - aprove는 한 번에 하나씩만 돌기 때문에, 선점으로 약 4시간을 잃었다.
  - 그래서 aprove 처리량이 시간당 1.37개였다. 선점이 없으면 시간당 약 2개다.
- 도구별 최대 RSS 중앙값/최대(GiB):

| aprove | natt | muterm | mint | nti |
|---|---|---|---|---|
| 10.8 / 16.4 | 2.2 / 4.4 | 1.0 / 1.1 | 0.8 / 1.0 | 0.3 / 0.6 |

## 파일
- results.tsv: 기록 171행 (symbol, tool, verdict, seconds, wall_seconds, peak_rss_bytes, finished_at, slot)
- summary.tsv, STATUS.txt, progress.json: 드라이버가 마지막으로 게시한 상태
- partial-summary.json: 집계(도구 판정과 RESOURCE_LIMIT는 따로 센다)
- comparison-paper.tsv: 대상 672쌍 전체의 논문 판정, 새 판정, same/differs/pending
- remaining.tsv: 결과 없는 501쌍. 시도 수, RESOURCE_LIMIT 시도 수, 선점 수, 중지 때 interrupted, 최대 중단 RSS를 담았다.
- config.json, config.sha256 (`658d0171…`), manifest.json (바이너리, 명세, 코드, 도구 파일 132개의 sha256), symbols.tsv (대상 심볼과 69145b19 slice 규칙 수, `verify slice --list-symbols`)
- resource-events.jsonl, worker-events.jsonl, stop.request
- binaries-sha256.txt, tools-sha256.txt, metadata-artifact-check.tsv, toolchain-notes.txt
- scripts/
  - prepare_termination.py: 실행 디렉터리를 만든다.
  - watch_termination.sh: 감시용이다.
  - summarize_partial_termination.py: 부분 결과를 집계한다.

## 원출력 보관(서버)
- `/work/runs/remeasure-69145b19/archives/termination-raw.tar.gz`
  - sha256 `9750d8928a5f91d54478dcf3e20d3c94cdcc21c93397945d3e726d061442387f` (51 MB, 파일 3160개)
  - 실행 디렉터리 전체와 위 스크립트가 들어 있다. 실행 디렉터리에는 tools/<tool>/jobs/<index>/attempt-*의 raw.tsv, 로그, proofs가 포함된다.

## 비고
- 합류성은 시작하지 않았다.
- `confluence_launch.py start`는 원본 종료성 실행이 complete, deadline_reached, interrupted 중 하나일 때만 진행한다. 이 실행은 `stopped`이므로 합류성의 `--source`로 쓸 수 없다.
