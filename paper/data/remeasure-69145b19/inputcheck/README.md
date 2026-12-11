# 원 서버 분석 입력 대조: 69145b19 빌드로 뽑은 112심볼 slice·TRS

- 빌드: 2026-12-11T10:16:38+09:00 – 10:16:45 (KST)
- 대조(slice·TRS 추출): 2026-12-11T10:17:25+09:00 – 10:19:20 (started_at.txt, finished_at.txt)
- 서버: d8af7f18d0ae (Docker 컨테이너) · AMD Ryzen 9 9950X 16-Core Processor · 논리 코어 32 · 메모리 121 GiB (MemTotal 127011480 kB, cgroup 상한 96 GiB) · Linux 6.17.0-41-generic
- 변경 집합 크기: **112** (함수 11, 관계 101). 대상은 ../changeset/termination-symbols.txt이고, confluence-symbols.txt와 집합이 같다.
- 69145b19 빌드 sha256: `37896221c80a6f084a59d2805379256cb04e307908c23cd456321dda332853c2`
  - new-rewrite 69145b19를 별도 worktree에서 `make exe`(dev 프로필, opam 스위치 spectecx / OCaml 5.1.1)로 빌드했다.
  - `make test`는 돌리지 않았다. 고정 사본(`sweeps/remeasure-69145b19/bin/spectec-69145b19`)은 `make exe` 직후에 떴다.
  - 측정 서버(d0b9b806ef52) 빌드 `39914de4…`와 해시가 다르다. 그러나 아래와 같이 분석 입력은 바이트 단위로 같다.
- 이 서버에서는 합류성 sweep(confluence-direct-30m-20261210-155810)이 측정 슬롯을 쓰고 있었다.
  - 그래서 이 단계의 빌드와 추출은 측정 슬롯 밖의 감시용 CPU(6,7,14,15,22,23,30,31)에 nice 19로 고정했다.

## 결과

| 항목 | 값 |
|---|---|
| `verify slice --color never --symbol S` stdout sha256 = changeset.tsv `slice_sha256_new` | **112 / 112** |
| `verify termination --color never --emit --symbol S` stdout sha256 = changeset.tsv `trs_sha256_new` | **112 / 112** |
| 종료 코드 0 | 224 / 224 |
| `verify slice --list-symbols` 규칙 수 = changeset.tsv `slice_rules_new` | 1020 / 1020 |

- 따라서 이 서버의 69145b19 빌드가 측정할 입력은 측정 서버의 입력과 바이트 단위로 같다.
- 명세 파일 순서는 논문 config.json에서 `--all` 뒤에 오는 순서다(spec-files.txt). 측정 서버의 changeset/spec-files.txt와 순서가 같다.

## 명세
- 103개 `.spectec`가 논문 종료성 실행의 명세 사본(`sweeps/termination-full-30m-20261125-153402/spec`)과 바이트 단위로 같다(`diff -rq`).
- `git diff 2b913d6c 69145b19 -- spectec/specs/p4`와 `git diff d3c94122 69145b19 -- spectec/specs/p4`는 비어 있다.
- 논문 metadata.json의 spec_sha256 `3e599321…`은 기록된 형식(정렬한 `<sha256><두 칸><상대 경로>` 줄의 sha256)대로 계산해도 재현되지 않았다.
  - 논문 실행 사본으로 계산해도 `f3017574…`가 나온다. 그래서 바이트 비교로 확인했다.

## 도구 (tools-sha256.txt)
- 이 서버의 도구는 논문 종료성 실행(11/25) manifest.json에 기록된 해시와 **모두 같다**.
  - aprove.jar, aprove/runme(`63051f36…`, `-Xss512m` 포함), NaTT.exe(`da1e2caa…`), natt++, mint, muterm/bin 전체, nti.jar(`e62e5105…`), nti/runme, z3(`e15df59f…`)
  - Java 25.0.3: java, lib/modules, libjvm.so
- 그래서 측정 서버와 달리 natt·nti 빌드나 runme·z3·Java가 논문과 섞이지 않는다.
  - 측정 서버의 차이는 ../termination/toolchain-notes.txt에 있다.
- 합류성:
  - Maude 3.5.1 `9dd4044e…`, MFE `src/CRChC/crchc3u.maude` `02b42f66…`: 둘 다 지정값과 같다.
  - 이 서버의 `spectec/tools/mfe`는 git 체크아웃이 아니어서 MFE 커밋은 확인할 수 없다(측정 서버는 094e3d26).

## 시작 전 점검 (scratchpad에서 실행한 뒤 지웠다)
1. prepare_termination.py(../termination/scripts와 같은 파일)로 만든 config.json을 논문 config와 비교했다.
   - symbols, 명령 경로(`verify termination`), TMPDIR, 시작·마감 시각 말고는 같다.
   - 같은 항목: 슬롯, 감시 CPU, memory_guard, memory_estimate, tool_slots, queue_seed, max_job_restarts, 1800/2400초, 각 도구의 환경 변수
   - 심볼 순서는 측정 서버 config와 같다.
2. 도구 6개 스모크: `ExternFunctionCall_eval`(비변경, 2규칙)을 `--timeout 20`으로 돌렸다.
   - 6개 모두 YES였고 논문 판정과 같다. aprove는 0.476초였다(논문 0.477초).
3. `confluence_launch.py prepare`를 시험 종료성 실행에 걸어 보았다.
   - 68작업 / 112심볼이 나왔다. 여러 심볼이 한 작업으로 묶인 것은 ArgumentList_ok 17, BlockElementStmtList_ok 18, ParserBlockElementStmtList_ok 5, InstDecl_objectInitializer_ok 5, Cast_impl 2, Cast_expl 2, $gen_constraint 2다.
   - 측정 서버 changeset README의 예상과 같다.

## 다음 단계: lambda10과 분할 (2026-12-11 사용자 결정)
- 종료성은 정의별(112개 그대로)로 재되, TRS가 같은 묶음은 한 서버에 둔다(split/trs-groups.json).
  - part A, lambda10: 관계 67개 × 6도구(split/part-a-lambda10-symbols.txt). 18·17·2·2 묶음 포함.
  - part B, 이 서버: 관계 34개 + 함수 11개 × 6도구(split/part-b-local-symbols.txt).
- 이 서버의 대기 스크립트(scripts/run_local_part.sh)는 confluence-direct-30m-20261210-155810이 끝나면 다음을 순서대로 한다.
  1. 합류성 재측정: 112심볼, 68 slice 묶음, direct CRC, 1800초.
     - 원본은 실행하지 않은 112심볼 종료성 준비본이고, 시작은 scripts/run_confluence_now.py가 한다.
  2. 종료성 part B: 270작업
- 처음 걸었던 112심볼 전체 대기(scripts/start_after_confluence_direct.sh)는 시작 전에 멈췄다.
- lambda10에 넘긴 파일 묶음은 to-lambda10-20261211.tar.gz다(sha256 `eea4bfd3…`). 들어 있는 것: 분할 목록, nti.jar, aprove/runme, z3

## 파일
- comparison.tsv: 심볼별 이 서버 digest와 changeset.tsv digest, same/differs
- digests-slice.tsv, digests-trs.tsv: (kind, index, symbol, exit, sha256(stdout))
- list-symbols-69145b19.tsv: `verify slice --list-symbols` (1020심볼, slice 규칙 수)
- spec-files.txt: 추출에 쓴 명세 경로(이 서버의 69145b19 worktree)
- binaries-sha256.txt, tools-sha256.txt
- scripts/: emit_one.sh, run_all.sh, start_after_confluence_direct.sh(멈춤), run_local_part.sh, run_confluence_now.py
- split/: part A·B 심볼 목록, TRS 묶음(trs-groups.json)

## 원출력 보관(서버)
- `/root/spectec-core/sweeps/remeasure-69145b19/archives/inputcheck-raw.tar.gz`
  - sha256 `58267cec92677b3f34267e22e3bbb12a46012e7e7d5cb0b3d1ca0ce0398029a5` (60 MB, 454항목)
  - 112심볼의 slice·TRS stdout/stderr와 시각 파일, 바이너리 해시가 들어 있다.
