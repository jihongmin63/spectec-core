# 변경 집합: d3c94122 → 69145b19 분석 입력 비교

- 시작: 2026-12-10T19:16:05+09:00 (KST) · 종료: 2026-12-10T19:25:48+09:00
  (보조 비교 2b913d6c는 supplement-2b913d6c/started_at.txt, finished_at.txt)
- 서버: d0b9b806ef52 (Docker 컨테이너) · AMD Ryzen 9 9950X 16-Core Processor · 논리 코어 32 · 메모리 121 GiB (MemTotal 127011464 kB) · Linux 6.17.0-41-generic
- 69145b19 빌드 sha256: `39914de4c71c562477eed0acfed1a04b308b181627f5d652f15c60fc52f71c60`
  (`make exe`, dev 프로필, opam 스위치 spectecx/OCaml 5.1.1. `dune build`로도 같은 해시가 나와 재현됨)
- d3c94122 빌드 sha256: `b97df5cba0f8d807f42408c6e3dc762d736c0048e79732f0f132307d9eb4e835`
- 명세: `spectec/specs/p4` 103파일. d3c94122와 69145b19 사이에 바이트 차이 없음(spec-files.txt).

## 결과

| 항목 | 값 |
|---|---|
| 심볼 | 1020 (논문 config.json의 symbols와 같은 집합) |
| CTRS slice(`verify slice --symbol`)가 바뀐 심볼 | **112** |
| 평문 TRS(`verify termination --emit --symbol`)가 바뀐 심볼 | **112** |
| 두 집합 일치 | 예. slice 규칙 수가 바뀐 112개와도 같음 |
| slice 규칙 수 변화 | 112개 모두 −2 |
| TRS 통계 변화 | 모두 eqs −2. rules −4·u −2·vars −1이 107개, rules −4·u −2·vars 0이 3개, rules −3·u −1·vars −1이 2개 |
| 종류 | 함수 11, 관계 101 |

함수 11개: `$chain_casts_recordTypeIR`, `$chain_casts_recordTypeIR_default`, `$cast_unary`, `$cast_binary`,
`$merge_constraint_prime`, `$merge_constraint`, `$merge_constraints`, `$gen_constraint`, `$gen_constraint_pair`,
`$infer_pair`, `$infer`.

- 종료성 대상 = termination-symbols.txt (TRS 변경 112). 합류성 대상 = confluence-symbols.txt (slice 변경 112). 두 파일의 집합은 같다.
- d3c94122의 slice 규칙 수는 논문 `paper/data/2026-12-06-134552/definitions.tsv`의 ctrs_rules와 1020/1020 일치한다.
- 결정성: 69145b19로 표본 30심볼(변경 10 + 비변경 20)의 slice·TRS를 다시 뽑았고, 60/60이 같은 digest였다(determinism-check.txt).

### 보조 비교: 논문 측정 번역기 2b913d6c
논문의 종료성 스냅샷(2026-12-06-134552)과 합류성 스냅샷(confluence-2026-12-07-204454)은 2b913d6c 빌드로 측정됐다(metadata.json의 recorded_git_commit, translator_sha256 146fa693…).
같은 명세에서 2b913d6c(`rewrite --ctrs --symbol`, `termination --emit --symbol`. 이 서버 빌드의 sha256은 45cc9347…)로 1020심볼을 뽑아 d3c94122와 비교했다.
**slice 0/1020, TRS 0/1020이 달랐다.** 따라서 이번 변경 집합(112) 밖의 908개 정의는 69145b19에서도 논문 측정 당시와 분석 입력이 바이트 단위로 같다.

## 파일
- changeset.tsv: 심볼별 old(d3c94122)/new(69145b19) slice 규칙 수, slice sha256, TRS 통계, TRS sha256, 변경 여부
- changeset-summary.json: 집계
- digests-<빌드>-<slice|trs>.tsv: 원 digest (label, kind, index, symbol, exit, sha256(stdout))
- list-<빌드>.txt: `verify slice --list-symbols` (심볼, slice 규칙 수)
- binaries-sha256.txt, tools-sha256.txt, metadata-artifact-check.tsv, toolchain-notes.txt: 바이너리·도구 해시와 출처
- test-69145b19-summary.txt: 69145b19 `make test` 통과 기록(`test_iter_depth: all tests passed` 포함, EXIT 0)
- scripts/: 계산에 쓴 스크립트

## 원출력 보관(서버)
- `/work/runs/remeasure-69145b19/archives/changeset-raw.tar.gz`
  sha256 `05be1f15cc1ce320e324639ab9a96eed3848b87dab12d263665f401b4fe91e6b` (368 MB):
  slice·TRS 원문(stdout, stderr), 2b913d6c 원문, 빌드·테스트 로그, 폐기한 첫 시도(아래)

## 비고
- 첫 계산 시도(19:12 KST 시작)는 폐기했다. `make test`가 `--profile=release`로 69145b19 main.exe를 다시 빌드해(sha 4ee13af9…) d3c94122(dev)와 프로필이 섞였기 때문이다.
  이후 모든 단계는 위 dev 빌드의 고정 사본(`/work/runs/remeasure-69145b19/bin/spectec-69145b19`)만 쓴다.
