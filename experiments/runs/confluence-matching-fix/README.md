# MFE 바인딩 조건 `:=` 수정: 번역기, 입력 대조, 재측정 준비

## 배경
- 12/10 합류성 전수(../confluence-direct-30m-20261210-155810, 289174eb)의 MFE 입력에서 일부 조건이 문제였다.
  - 289174eb의 lib/rewrite/maude/to_mfe.ml은 조건을 CTRS join 형태 `s = t`로 출력했다.
  - 패턴 t에 아직 묶이지 않은 변수가 있으면 Maude가 "variable … is used before it is bound"를 경고한다.
  - 그런 모듈은 admissible하지 않다. CRC의 판정은 admissible 모듈을 전제한다.
- 경고가 붙은 작업은 259개이고, 그중 YES가 109개다(../confluence-direct-30m-20261210-155810/mfe-warnings.tsv).
- 경고 YES를 텍스트로 `:=` 고쳐 다시 돌린 결과는 ../mfe-warning-recheck-20261212-142944에 있다.
  - 짧은 94작업이 YES 25, MAYBE 69로 나왔다.
- 사용자 결정(2026-12-12 16시경): 번역기를 고치고, 입력이 바뀌는 작업을 종료성 part B가 끝난 뒤 6슬롯으로 재측정한다.
  - 논문에서는 번역기 수정으로 다루고 따로 서술하지 않는다.

## 번역기 (SOURCE.txt)
- new-rewrite 634eece0 "fix(rewrite): print binding conditions to the MFE as matching conditions". 부모는 69145b19다.
  - 패턴에 새 변수가 있는 조건은 `t := s`로 출력한다. 나머지 조건은 그대로 `s = t`다.
- `git diff 69145b19 634eece0` = fix-69145b19.patch, sha256 `be8c6d10b38cff7122ad8daafce10ff1b0688d68f4a93b2769acc3d849956c22`
- 측정용 바이너리: 원 서버 sweeps/confluence-matching-fix/bin/spectec, sha256 `7b449bc47dc1bbcb7af6ebf5ab45559f070c57588cd5ae33788480b4ccfe24d7`
  - 12/12 15:54에 커밋 전 같은 트리에서 `make exe`(dev profile)로 빌드했다.
- 시험(12/12): test_rewrite 단위 시험 3개를 추가했다. rewrite 단위 시험과 CLI 스냅샷 시험이 통과했다.

## 입력 대조 (feeddiff/, 12/12 15:55–16:01)
- 방법: code/feed_diff.py가 828작업마다 새 바이너리로 MFE 입력을 만들고, 측정 때 기록된 입력과 비교한다.
  - capture_mfe.py에 `MFE_REAL_MAUDE=/bin/true`를 주어 입력만 받았다.
  - 비교 기준: 908정의는 12/10 전수의 입력, 69145b19에서 바뀐 112정의는 12/12 재측정의 입력.
- 결과(feeds.tsv): 828작업 중 **451 바뀜, 377 같음**.
  - 바뀐 451작업 = 12/10 전수 383 + 12/12 재측정 68(112정의 전부)
  - 바뀐 작업의 기존 판정: TIMEOUT 323, YES 109, MAYBE 16, RESOURCE_LIMIT 3
- code/check_feed_diff.py(check.txt, 16:46 재확인): 바뀐 451작업 모두 기록된 입력에 텍스트 `:=` 변환을 한 결과와 바이트 단위로 같다(조건 134,169개).
  - 같은 377작업에는 바꿀 조건이 없다. 289174eb와 69145b19 사이의 to_mfe 정리는 출력을 바꾸지 않았다.
- 경고 259작업보다 범위가 넓은 이유: 시간 안에 끝나지 않은 TIMEOUT 작업은 경고가 출력되기 전에 끊겼다.

## 재측정 준비 및 범위 조정 (extern 제외 390작업)
- source-451-unstarted/: 바뀐 451작업의 심볼 642개(종료성 논문 순서). code/make_source.py가 source-112-unstarted를 본떠 만들었다(12/12 16:03).
- dryrun-prepare/: `run_confluence_now.py --no-start`로 642심볼을 묶었다(12/12 16:25). 451작업이 나왔고 feeddiff와 같은 묶음이다.
- **2026-12-13 15:26 범위 조정(extern 평가 미지원 151정의 제외):**
  - 논문이 extern 호출 평가 루트 3개에 의존하는 151정의(+ 빈 관계 1정의)를 평가 모집단에서 제외해 평가 범위가 **868정의**(766 CRC 작업)가 됐다.
  - 바뀐 451작업(642정의) 가운데 제외된 61작업(151정의)을 빼고 남은 **390작업(491정의)**만 재측정 대상으로 확정했다(`source-390-unstarted/`).
  - 런타임에도 작업당 32 GiB RSS 상한(`job_rss_limit_bytes = 32 GiB`)을 적용하도록 `run_confluence_now.py`와 `termination_full.py`를 갱신하고 대기 프로세스를 교체했다(`waiter-launch.json`, `WAITER-STATUS.txt`, `waiter.log`).

## 재측정 실행 결과 (`confluence-direct-30m-20261213-extern-filtered/`)
- 시작: 2026-12-13T23:38:30+09:00 (KST) · 종료: 2026-12-14T22:49:01+09:00 · 상태 **complete** (390 / 390)
  - 종료성 Part B 완료 직후 `code/start_after_part_b.sh`가 자동으로 시작했다.
- 결과(390작업 / 491정의):
  - **YES 31, MAYBE 92, TIMEOUT 264, RESOURCE_LIMIT 3** (ERROR 0, HARNESS_TIMEOUT 0)
  - 기존 판정과 비교하면 경고형 YES 109작업이 **YES 31 · MAYBE 78**로 갈렸고, 나머지(TIMEOUT 264, MAYBE 14, RESOURCE_LIMIT 3)는 판정이 그대로다.
  - `mfe-warnings.tsv`: 390작업 가운데 Maude `"is used before it is bound"` 경고는 **0건**이다.

## 논문 숫자
- 평가 범위 868정의(766작업)의 합류성 결과 = 이 재측정의 **390작업(491정의)** + 입력이 바뀌지 않은 12/10 전수 중 범위 내 **376작업(377정의)** (제외된 빈 관계 1작업 제외).
  - 합산(868정의, 32 GiB `MEMORY_LIMIT` 기준): **YES 302, MAYBE 96, TIMEOUT 465, MEMORY_LIMIT 5**.
- 수정 전 12/10 전수의 논문 형식 스냅샷과 MAYBE 쌍 분류는 ../confluence-direct-30m-20261210-155810/paper-snapshot-2026-12-12-143439에 있다.
  - 이 스냅샷은 논문에 쓰지 않는다. 바뀐 작업의 판정이 수정 전 입력에서 나왔기 때문이다.

## 원출력 (원 서버 /root/spectec-core/sweeps/confluence-matching-fix)
- confluence-direct-30m-20261213-extern-filtered/: 실행 디렉터리 전체(MFE 입출력 포함, `RAW.txt` 참조)
- feeddiff/feeds/: 바뀐 451작업의 새 MFE 입력(426 MB)
- bin/spectec(28 MB), dryrun-prepare/spec, source-451-unstarted/spec, source-390-unstarted/spec: sha256은 각 manifest.json에 있다.
