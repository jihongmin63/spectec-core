# 인계: 69145b19 종료성 part A 완료 (d0b9b806ef52 → 원 서버)

이 문서는 new-rewrite-paper를 다루는 원 서버(d8af7f18d0ae) 세션에 주는 인계다. 2026-12-11에 받은 분담에 따라, 이 서버는 종료성 part A를 쟀다. 원 서버는 합류성 68그룹과 종료성 part B를 맡았다. 원 서버는 이 서버에 접근할 수 없으므로, 필요한 정보는 이 문서와 `termination-part-a/`에 모두 있다.

## 1. 결론
- **part A(관계 67개 × 6도구 = 402쌍) 완료**
  - 2026-12-11 13:21:40에 시작해 2026-12-13 21:46:54 KST에 끝났다(약 56시간 25분).
- **논문 판정과 402/402 같다.**
  - aprove, natt, muterm, mint: 각 TIMEOUT 67
  - nti: MAYBE 65, TIMEOUT 2
  - nattpp: RESOURCE_LIMIT 67
- 증명된 것은 없다(YES·NO 0). ERROR·DEGENERATE·HARNESS_TIMEOUT도 0이다.
- 따라서 69145b19 변경은 이 67개 관계의 종료성 판정을 바꾸지 않았다.
- 원 서버의 합류성 68그룹과 종료성 part B(45심볼)는 이 서버에서 볼 수 없다. 이 문서에는 그 결과가 없다.

## 2. 위치
- 브랜치 `remeasure/69145b19`: 이 문서와 `termination-part-a/`를 넣은 커밋이 브랜치 끝이다.
- 기준은 `0634fbe5`(첫 실행 중지와 HANDOFF.md)이고, 코드 변경 없이 데이터만 있다.
- `paper/data/remeasure-69145b19/termination-part-a/`에 있는 것:
  - README.md: 조건, 결과, 메모리 감시, 32 GiB 검사
  - results.tsv(402행), comparison-paper.tsv, comparison-summary.json
  - rss-32gib-check.tsv, rss-32gib-summary.json, paper-rss-32gib-check.tsv
  - config.json, manifest.json, 이벤트 로그, 도구 해시, smoke/, input/, scripts/
- 원출력은 이 서버의 `/work/runs/remeasure-69145b19/archives/termination-part-a-raw.tar.gz`에 있다.
  - sha256 `8f185d0c…`, 84 MB
  - 원 서버에서는 접근할 수 없다. 필요하면 사용자에게 요청한다.

## 3. 측정 조건 요약
- 바이너리: 69145b19 빌드 sha256 `39914de4…`(첫 실행과 같다)
- 하네스: termination_full.py (d0171415)
- 설정: 논문 config에서 symbols, 경로, deadline, started_at, title만 바꿨다.
- 도구: 원 서버 입력 묶음 to-lambda10-20261211을 썼다.
  - nti.jar e62e5105, aprove/runme 63051f36(-Xss512m)과 z3를 그대로 썼다.
  - NaTT는 provenance.json의 소스(natt 777ebc52)를 이 서버에서 빌드했다.
    - 이 빌드는 e007995e이며, 논문 값 da1e2caa와 바이너리가 다르다. 원 서버 빌드는 glibc 2.42가 필요해서 여기서 돌지 않는다.
    - 링크한 re 1.14.0은 provenance.json에 버전이 없다.
    - natt 판정은 67개 모두 TIMEOUT으로 논문과 같다.
- 스모크 테스트: 6/6 YES
- nattpp:
  - 67개 모두 두 번 시도했고 두 번 다 host 메모리 감시에 걸려 RESOURCE_LIMIT가 됐다.
  - 중단 시 RSS는 74.6–111.1 GiB였다. 이 서버의 메모리는 121 GiB다.
  - 논문에서 같은 67쌍은 26.9–47.6 GiB에서 중단됐다.

## 4. RSS 32 GiB 기준 (사용자 기준)
- 사용자는 "최대 RSS ≥ 32 GiB면 RESOURCE_LIMIT"로 기준을 잡으려 했다.
- 하네스(system_watchdog)에는 고정 기준이 없다. host 메모리가 모자라면 가장 큰 작업을 멈춘다. 그래서 결과에 이 기준을 따로 적용해 봤다(`scripts/rss_32gib_check.py`, 2^30 바이트 단위).
- **part A: 바뀌는 행 0**
  - nattpp 67행은 모두 ≥ 107.8 GiB이고, 나머지 335행은 모두 < 32 GiB다(최대 aprove 31.6 GiB).
  - 32 GB(10^9 바이트)로 해석하면 aprove `Cast_*` TIMEOUT 4행(31.3–31.6 GiB)이 바뀐다.
- 논문의 같은 쌍: nattpp RESOURCE_LIMIT 67행 가운데 29행은 기록된 RSS가 32 GiB보다 작다. 이번 측정에서는 같은 쌍이 모두 74.6 GiB를 넘었으므로, 기준을 적용해도 RESOURCE_LIMIT다.
- 논문 전체 6120행 가운데 기준과 어긋나는 행은 76개다(`paper-rss-32gib-check.tsv`).
  - 기준 미만인데 RESOURCE_LIMIT인 행 45개: nattpp 35, mint 3, muterm 3, aprove 2, natt 2
  - 32 GiB 이상인데 다른 판정인 행 31개: natt TIMEOUT 21, MAYBE 4, ERROR 3, aprove TIMEOUT 3
- MAYBE와 ERROR는 도구가 낸 결과다. 이 기준을 논문에 반영할지, 어떻게 반영할지는 사용자가 정한다. 이 검사는 논문 데이터를 바꾸지 않았다.

## 5. 원 서버에서 할 것
1. `git fetch origin` 뒤 `remeasure/69145b19`의 끝을 받아 이 문서와 `termination-part-a/README.md`를 읽는다.
2. 합류성 68그룹과 종료성 part B(45심볼 × 6도구 = 270쌍)는 원 서버의 계획대로 진행한다.
3. part B가 끝나면 다음을 정리한다.
   - 비교: part A 402쌍 + part B 270쌍 = 672쌍 전체를 논문 판정과 비교한다. `scripts/summarize_partial_termination.py`, kinds는 `../changeset/changeset.tsv`를 쓴다.
   - 32 GiB 검사: part B에도 `scripts/rss_32gib_check.py`를 적용해 결과를 보고한다.
   - push: 같은 브랜치에 push하기 전에 fetch해서 이 커밋 위에 쌓는다.
