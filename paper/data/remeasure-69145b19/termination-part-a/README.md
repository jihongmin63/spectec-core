# 종료성 part A: 69145b19 변경 관계 67개 × 6도구 (완료)

- 시작: 2026-12-11T13:21:40+09:00 (KST) · **완료: 2026-12-13T21:46:54+09:00** (약 56시간 25분), 상태 `complete`
- 나눈 방식:
  - 중지한 첫 실행(../termination, 171/672)을 이어 가지 않고, 대상을 두 서버로 나눠 처음부터 다시 쟀다.
  - 이 서버 = part A: 관계 67개 × 6도구 = 402쌍
  - 원 서버(d8af7f18d0ae) = part B: 45심볼(관계 34, 함수 11), 합류성 68그룹 다음에 잰다.
  - 대상 목록은 원 서버가 보낸 입력 묶음 to-lambda10-20261211의 `split/part-a-lambda10-symbols.txt`다(input/, SHA256SUMS 확인).
  - config.json의 symbols는 이 목록과 순서까지 같다.
- 서버: d0b9b806ef52 (Docker 컨테이너) · AMD Ryzen 9 9950X 16-Core Processor · 논리 코어 32 · 메모리 121 GiB · Linux 6.17.0-41-generic (첫 실행과 같은 서버)
- 바이너리: 69145b19 빌드, sha256 `39914de4c71c562477eed0acfed1a04b308b181627f5d652f15c60fc52f71c60` (binaries-sha256.txt)
- 하네스: `eval/sweeps/termination_full.py` (new-rewrite-paper d0171415). CLI는 `verify termination`.
- 설정(config.json, config.sha256 `b5f569a9…`):
  - 논문 `paper/data/2026-12-06-134552/config.json`을 바탕으로 scripts/prepare_termination.py로 만들었다.
  - 논문 값과 다른 것: symbols(67개), 경로, deadline_epoch, started_at, status_title
  - 나머지는 논문 값 그대로다:
    - 슬롯 6개 × 논리 CPU 4개
    - memory_mode system_watchdog (host 8 GiB / cgroup 12 GiB 예약), resource_retries 1
    - tool_slots aprove=1
    - timeout 1800초, 외부 제한 2400초
- 도구: aprove, natt, muterm, nti, mint, nattpp. 해시와 출처는 tools-sha256.txt, toolchain-notes.txt, metadata-artifact-check.tsv에 있다.
  - 첫 실행과 달라진 것:
    - nti.jar: e62e5105로 바꿨다. 논문 값과 같다.
    - aprove/runme: 63051f36로 바꿨다(`-Xss512m`, z3를 PATH에 둔다).
    - NaTT: 원 서버 provenance.json의 소스(natt 777ebc52)를 여기서 빌드했다. e007995e이며 논문 값 da1e2caa와 다르다. 원 서버 빌드는 glibc 2.42가 필요해서 여기서 돌지 않는다.
    - 링크한 re 1.14.0은 provenance.json에 버전이 없다.
  - aprove.jar, natt++, mint, muterm, nti.jar은 논문 metadata.json과 같다.
  - 스모크 테스트(smoke/): 2026-12-11 13:20:52–13:21:00 KST에 `ExternFunctionCall_eval`, timeout 20초로 돌렸다. 6도구 모두 YES로, 논문과 같다.

## 결과 (402 / 402)

| 도구 | 판정 | 논문 |
|---|---|---|
| aprove | TIMEOUT 67 | TIMEOUT 67 |
| natt | TIMEOUT 67 | TIMEOUT 67 |
| muterm | TIMEOUT 67 | TIMEOUT 67 |
| nti | MAYBE 65, TIMEOUT 2 (`Cast_impl`, `Cast_impl_neq`) | MAYBE 65, TIMEOUT 2 |
| mint | TIMEOUT 67 | TIMEOUT 67 |
| nattpp | RESOURCE_LIMIT 67 | RESOURCE_LIMIT 67 |

- **논문 판정과 402/402 같다**(comparison-paper.tsv, comparison-summary.json).
- 증명된 것이 없다: YES·NO 0이다.
- ERROR, DEGENERATE, HARNESS_TIMEOUT도 모두 0이다.
- 따라서 69145b19 변경이 이 67개 관계의 종료성 판정을 바꾸지 않았다.
- 도구별 마지막 결과(KST):
  - natt, muterm, nti, mint: 12-12 13:25–13:38
  - aprove: 12-13 06:05 (aprove는 한 번에 하나씩 돈다)
  - nattpp: 12-13 21:46

### 메모리 감시 (resource-events.jsonl 186건, worker-events.jsonl 119건)
모든 중단 사유는 `host available memory below reserve`이다.

- **nattpp, 선점이 아닌 중단 134건:**
  - 67심볼이 각각 2회씩 중단됐다. 재시도(resource_retries 1) 뒤에도 중단돼 RESOURCE_LIMIT로 확정됐다.
  - 시도 시간: 622–1292초 (중앙값 867)
  - 중단 시 최대 RSS: 74.6–111.1 GiB (중앙값 106.8)
  - 논문에서 같은 67쌍: wall 300–567초 (중앙값 397), 최대 RSS 26.9–47.6 GiB (중앙값 32.5)
  - 감시는 host에 남은 메모리를 기준으로 하므로, 서버 메모리가 크면 더 오래, 더 크게 자란 뒤에 중단된다.
- **선점 52건:** aprove 39, natt 13
  - 더 큰 작업에 메모리를 내주느라 중단된 것이다.
  - 재시도 횟수에 들어가지 않고 판정에도 영향이 없다.
- 도구별 최대 RSS(results.tsv, GiB):

| 도구 | 중앙값 | 최대 |
|---|---|---|
| aprove | 7.1 | 31.6 |
| nti | 0.3 | 12.3 |
| natt | 2.3 | 3.9 |
| muterm | 0.8 | 3.1 |
| mint | 0.8 | 0.8 |
| nattpp | 110.4 | 111.1 |

  - nattpp는 마지막 시도의 값이다.
  - RSS는 프로세스 트리의 표본 합이라서 공유 페이지가 중복될 수 있다.

### RSS 32 GiB 기준 검사 (rss-32gib-check.tsv, rss-32gib-summary.json, scripts/rss_32gib_check.py)
- 기준:
  - 사용자 기준은 "최대 RSS ≥ 32 GiB면 RESOURCE_LIMIT"이다. 32 GiB는 2^30 바이트 단위로 해석했다.
  - 하네스는 고정 기준이 아니라 host 메모리 부족 때 가장 큰 작업을 멈춘다. 그래서 결과에 이 기준을 따로 적용해 봤다.
- **part A: 바뀌는 행 0.**
  - nattpp 67행은 모두 ≥ 107.8 GiB이다.
  - 나머지 335행은 모두 < 32 GiB이다. 가장 큰 것은 aprove `Cast_impl_neq` 31.6 GiB다.
  - 32 GB(10^9 바이트)로 해석하면 바뀌는 행이 있다. aprove TIMEOUT 4행(`Cast_impl`, `Cast_impl_neq`, `Cast_expl`, `Cast_expl_neq`, 31.3–31.6 GiB)이 RESOURCE_LIMIT가 된다.
- 논문의 같은 402쌍:
  - nattpp RESOURCE_LIMIT 67행 가운데 29행은 기록된 RSS가 32 GiB보다 작다(STOPPED_BELOW_32GIB).
  - 이번 측정에서는 같은 67개가 모두 첫 시도에서 74.6 GiB를 넘었다. 따라서 기준을 적용해도 RESOURCE_LIMIT다.
- 논문 전체 6120행 가운데 기준과 어긋나는 76행(paper-rss-32gib-check.tsv):
  - 기준 미만인데 RESOURCE_LIMIT로 기록된 행 45개: nattpp 35, mint 3, muterm 3, aprove 2, natt 2
  - 32 GiB 이상인데 다른 판정으로 기록된 행 31개: natt TIMEOUT 21, MAYBE 4, ERROR 3, aprove TIMEOUT 3
  - 이 가운데 MAYBE와 ERROR는 도구가 낸 결과다. 기준을 그대로 적용하면 도구 결과를 덮어쓰게 된다.
  - 이 검사는 논문 데이터를 바꾸지 않는다.

## 파일
- results.tsv: 402행 (symbol, tool, verdict, seconds, wall_seconds, peak_rss_bytes, finished_at, slot)
- summary.tsv, STATUS.txt, progress.json: 드라이버가 마지막으로 게시한 상태
- comparison-paper.tsv, comparison-summary.json: 논문 판정과 비교한 결과. scripts/summarize_partial_termination.py가 만들었고, 남은 쌍이 없어서 remaining.tsv는 두지 않았다.
- rss-32gib-check.tsv, rss-32gib-summary.json, paper-rss-32gib-check.tsv: 위 32 GiB 검사
- config.json, config.sha256, manifest.json (바이너리, 명세, 코드, 도구 파일의 sha256), symbols.tsv
- resource-events.jsonl, worker-events.jsonl
- binaries-sha256.txt, tools-sha256.txt, metadata-artifact-check.tsv, toolchain-notes.txt, natt-build.log
- input/: 원 서버 입력 묶음의 SHA256SUMS와 part A 목록
- smoke/: 스모크 테스트 스크립트, 판정, 로그
- scripts/:
  - prepare_termination.py: 실행 디렉터리를 만든다.
  - watch_termination_part_a.sh: 측정을 감시한다.
  - summarize_partial_termination.py: 논문 판정과 비교한다.
  - rss_32gib_check.py: 32 GiB 기준을 검사한다.

## 원출력 보관(서버)
- `/work/runs/remeasure-69145b19/archives/termination-part-a-raw.tar.gz`
  - sha256 `8f185d0cceb75efea32e3bde6c1ee6a2c7e56eac878ec2bb8d9fef5407a8723b` (84 MB, 항목 6140개)
  - 실행 디렉터리 전체가 들어 있다. tools/<tool>/jobs/<index>/attempt-*의 raw.tsv, 로그, proofs, resource-limit.json과 tools/<tool>/tmp를 포함한다.
  - smoke-part-a-20261211, provenance-part-a, 위 스크립트 세 개(rss_32gib_check.py 제외)도 들어 있다.
- 도구 사본 `/work/runs/remeasure-69145b19/tools-part-a-20261211`(858 MB)은 묶지 않았다. 해시는 tools-sha256.txt에 있다.
