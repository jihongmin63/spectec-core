# 합류성 재측정: 69145b19 분석 입력 변경 112정의 (68 slice 묶음)

- 시작: 2026-12-12T07:29:48+09:00 (KST) · 종료: 2026-12-12T13:30:33+09:00 · 상태 **complete**
  - 07:25:54에 confluence-direct-30m-20261210-155810이 끝난 것을 대기 스크립트가 확인하고 시작했다.
  - 시작 스크립트: ../inputcheck/scripts/run_local_part.sh, run_confluence_now.py
- 서버: d8af7f18d0ae (Docker 컨테이너) · AMD Ryzen 9 9950X 16-Core Processor · 논리 코어 32 · 메모리 121 GiB (cgroup 상한 96 GiB) · Linux 6.17.0-41-generic
- 변경 집합 크기: **112** (함수 11, 관계 101, ../changeset/confluence-symbols.txt)
  - slice가 바이트 단위로 같은 것을 묶으면 **68작업**이다. 묶음 크기는 18, 17, 5, 5, 2, 2, 2이고 나머지 61개는 단독이다.
- 69145b19 빌드 sha256: `37896221c80a6f084a59d2805379256cb04e307908c23cd456321dda332853c2` (../inputcheck)
- 하네스: eval/sweeps @ d0171415 고정 사본
  - run/manifest.json의 git_commit `2aca0ed8`은 준비 시점 메인 worktree의 HEAD다. 실행한 코드는 run/code/에 있다.
- 방법: confluence_launch.py 기본값과 같다.
  - direct CRC, 정규화 재시도 없음
  - 검사당 1800초, Full Maude 적재 240초, 작업 외부 제한 2400초
  - 6슬롯 × 논리 CPU 4개
- 원본(--source): source-112-unstarted
  - 112심볼 종료성 실행 디렉터리를 준비만 하고 실행하지 않은 것이다.
  - 바이너리, 명세, 심볼 목록, 슬롯 정책만 빌려준다(source-112-unstarted-*.json, NOT-RUN.txt).
- 도구: Maude 3.5.1 `9dd4044e…`, crchc3u.maude `02b42f66…`, mfe.maude `f8275bce…`, full-maude351.maude `b2881abc…`

## 결과

| 판정 | 작업 | 정의 |
|---|---|---|
| TIMEOUT | 68 | 112 |

- 68작업 모두 1803–1804초에 끝났다. ERROR, HARNESS_TIMEOUT, RESOURCE_LIMIT는 없다.
- **이전 번역기 측정과 비교:** confluence-direct-30m-20261210-155810(289174eb, 원 서버)의 같은 112정의 판정도 모두 TIMEOUT이다. 그래서 112/112가 같다.
  - 그 측정은 ../../../../experiments/runs/confluence-direct-30m-20261210-155810에 있다.
- MFE 경고("variable … is used before it is bound"): 2작업(`$chain_casts_recordTypeIR`, `$chain_casts_recordTypeIR_default`), 각 8건이다.
  - 둘 다 TIMEOUT이다. 작업별 표는 mfe-warnings.tsv에 있다.

## 파일
- run/: 실행 디렉터리의 기록
  - config, plan, manifest, progress, results, summary, groups, slices, symbols, code, slots
  - jobs.jsonl: 작업별 result.json
  - RAW.txt: 원출력 위치
- mfe-warnings.tsv: 작업별 Maude 경고 수, 경고가 붙은 변수와 문장 머리
- source-112-unstarted-{config,manifest}.json, source-112-unstarted-NOT-RUN.txt

## 원출력 보관(서버)
- `/root/spectec-core/sweeps/remeasure-69145b19/archives/confluence-raw.tar.gz`
  - sha256 `0b12687fcb2f7fcb819a196958ce1d6161773b62db6428b08423b049ff858b93` (25 MB, 1117항목)
  - 들어 있는 것: 실행 디렉터리 전체(MFE 입력·출력 포함), source-112-unstarted의 설정 파일
