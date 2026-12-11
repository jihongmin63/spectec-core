# 인계: spectec-core 69145b19 재측정 — 다른 서버에서 한 것과 원 서버에서 이어서 할 것

이 문서는 new-rewrite-paper를 다루는 원 서버 세션에 주는 인계다. 이 세션은 측정한 서버에 접근할 수 없으므로, 필요한 정보는 전부 이 문서와 아래 브랜치에 있다.

## 1. 결론부터
- **변경 집합과 실행 일치는 끝났다.** 종료성은 **171/672에서 중지**했고 합류성은 **시작하지 않았다.**
  - 사용자 요청으로 중지했다. 원 서버에서 이어서 측정한다.
- 변경 집합:
  - 69145b19("fix(rewrite): depth-2 iteration 변수를 원소로 step")에서 분석 입력이 바뀐 정의는 **112개**다.
  - 커밋 메시지의 주장(112개, 각 −2규칙)이 맞다. TRS 쪽과 slice 쪽 집합도 같다.
  - 논문 측정 번역기 2b913d6c는 d3c94122와 1020개 전부 바이트 단위로 같았다. 따라서 **나머지 908개 정의의 논문 측정값은 69145b19에도 그대로 유효하다.**
- 실행 일치(69145b19, P4 코퍼스 전체 1568개):
  - 인터프리터 통과 1239 → Maude 값 **1239/1239 MATCH**
  - 통상 거부 297 → Maude **297/297 STUCK**
- 종료성(부분): 기록한 171쌍이 **모두 미증명**(TIMEOUT 132, MAYBE 39)이고, **논문 판정과 171/171 같다.** 증명된 것은 없다.

## 2. 브랜치와 결과 위치
- 브랜치: `remeasure/69145b19` (origin/new-rewrite-paper d0171415에서 분기, 코드 변경 없이 데이터만 있음)
  - 7ecbdf10 변경 집합
  - 539522f2 실행 일치
  - 종료성 부분 결과와 이 문서: 이 파일이 들어 있는 커밋(브랜치 끝)
- new-rewrite와 new-rewrite-paper에는 push하지 않았고 병합도 하지 않았다.
- 디렉터리 `paper/data/remeasure-69145b19/`:
  - `changeset/`:
    - changeset.tsv: 1020심볼의 old/new slice 규칙 수, slice sha256, TRS 통계, TRS sha256
    - termination-symbols.txt, confluence-symbols.txt: 각 112개
    - supplement-2b913d6c/, 도구·바이너리 해시, README.md
  - `validation/`: summary.json, joint.tsv, interp/maude/match.tsv, status-crosstab.tsv, run.log, README.md
  - `termination/`:
    - results.tsv (171행), comparison-paper.tsv (672쌍), remaining.tsv (501쌍)
    - partial-summary.json, config.json, manifest.json, 이벤트 로그, scripts/, README.md

## 3. 측정 서버와 바이너리
- 서버: d0b9b806ef52 (Docker 컨테이너) · AMD Ryzen 9 9950X 16-Core Processor · 논리 코어 32 · 메모리 121 GiB (MemTotal 127011464 kB) · Linux 6.17.0-41-generic
  - CPU 토폴로지는 논문 config.json의 topology와 같다(SMT 짝 0/16…, L3 0–7 / 8–15).
- 69145b19 빌드 sha256 `39914de4c71c562477eed0acfed1a04b308b181627f5d652f15c60fc52f71c60`
  - `make exe`, dev 프로필, OCaml 5.1.1
  - `make test`(test_iter_depth 포함) 통과
- d3c94122 빌드 sha256 `b97df5cba0f8d807f42408c6e3dc762d736c0048e79732f0f132307d9eb4e835`
- 2b913d6c 빌드(보조 비교용) sha256 `45cc9347a6ed8b0822aafa65f63685d18dd513b5106e63f29787348e17eecb57`
- 명세: `spectec/specs/p4` 103파일. d3c94122와 69145b19 사이에 차이가 없다. spec_tree_sha256 `3e599321…`은 논문 값과 같다.
- Maude 3.5.1 sha256 `9dd4044e…`, MFE src/CRChC/crchc3u.maude sha256 `02b42f66…`: 둘 다 지정값과 같다.

## 4. 단계별 결과

### 4.1 변경 집합 (2026-12-10 19:16–19:25 KST)
- 방법: d3c94122와 69145b19 빌드로 1020심볼 각각에 대해 다음 두 출력을 뽑아 stdout의 sha256을 비교했다.
  - `verify slice --color never --symbol S <103파일>`
  - `verify termination --color never --emit --symbol S <103파일>`
- 바뀐 수:
  - slice 112, TRS 112, slice 규칙 수 112. 세 집합이 같다.
  - slice 규칙 수는 112개 모두 −2다.
  - TRS는 모두 eqs −2. 이 가운데 rules −4·u −2·vars −1이 107개, rules −4·u −2·vars 0이 3개, rules −3·u −1·vars −1이 2개다.
- 함수 11개: `$chain_casts_recordTypeIR`, `$chain_casts_recordTypeIR_default`, `$cast_unary`, `$cast_binary`, `$merge_constraint_prime`, `$merge_constraint`, `$merge_constraints`, `$gen_constraint`, `$gen_constraint_pair`, `$infer_pair`, `$infer`
- 관계 101개
- 결정성: 표본 60/60이 같은 digest였다.
- d3c94122 slice 규칙 수는 논문 definitions.tsv의 ctrs_rules와 1020/1020 같다.
- 합류성 그룹 예상: 112개 중 서로 다른 slice는 **68개**다. 여러 심볼이 한 그룹에 묶인 경우:
  - ArgumentList_ok 17
  - BlockElementStmtList_ok 18
  - ParserBlockElementStmtList_ok 5
  - InstDecl_objectInitializer_ok 5
  - Cast_impl 2, Cast_expl 2
  - $gen_constraint 2

### 4.2 실행 일치 (2026-12-10 19:37:00–20:08:53 KST, 단독 실행, exit 0)
- 하네스: `eval/validation/check_diff_p4.sh` (d0171415), 기본 설정. EXE와 BIN은 69145b19 빌드다.
- 단계별 결과:
  - Phase A 인터프리터: PASS 1239, REJECT 297, PARSE_ERROR 29, TIMEOUT 2, ERROR 1
  - Phase B Maude: OK 1240, STUCK 298, ERROR 30
  - Phase D: MATCH 1239
- summary.json 집계:
  - interp_success 1239 검사, 1239 일치, 불일치 0
  - rejection 297 검사, 297 stuck 일치
  - 미해결 32: timeout 2, parse_error 29, error 1
- 미해결 개별 프로그램:
  - `issue1944.p4`: 인터프리터 TIMEOUT, Maude OK. 알려진 soundness 사례다.
  - `width_e.p4`: 인터프리터 TIMEOUT, Maude ERROR
  - `init-entries-error3-bmv2.p4`: 인터프리터 ERROR, Maude STUCK
  - PARSE_ERROR 29개: 모두 Maude ERROR
- 이 결과로 `paper/sections/validation.tex`의 `\pending` 표를 채울 수 있다.

### 4.3 종료성 (부분) (2026-12-10 20:10:11 시작, 2026-12-11 10:04:52 KST 중지)

| 도구 | 기록/112 | 판정 | 남음 |
|---|---|---|---|
| aprove | 19 | TIMEOUT 19 | 93 |
| natt | 38 | TIMEOUT 38 | 74 |
| nattpp | 0 | – | 112 |
| muterm | 38 | TIMEOUT 38 | 74 |
| nti | 39 | MAYBE 39 | 73 |
| mint | 37 | TIMEOUT 37 | 75 |

- YES·NO·ERROR·DEGENERATE·HARNESS_TIMEOUT 0
- RESOURCE_LIMIT로 확정된 행: 0
- 기록된 행은 모두 관계다. 함수 66쌍은 아직 차례가 오지 않았다.
- 논문에서 이 112심볼의 판정(비교 기준):
  - aprove TIMEOUT 112
  - natt TIMEOUT 111, RESOURCE_LIMIT 1
  - muterm TIMEOUT 112
  - nti MAYBE 101, TIMEOUT 11
  - mint TIMEOUT 110, RESOURCE_LIMIT 2
  - nattpp MAYBE 2, RESOURCE_LIMIT 110
- 메모리 감시 87건:
  - **nattpp 첫 시도 38건이 중단됐다.** 835–988초 만에 최대 RSS 86–106 GiB(중앙값 99)에서 멈췄다. 재시도가 3회 남아 있어 아직 확정되지 않았다.
  - 논문에서는 이 110개가 중앙값 420초, 33 GiB(최대 48.6)에서 RESOURCE_LIMIT가 됐다.
  - 선점은 aprove 34, natt 9, nattpp 6건이다. 판정에는 영향이 없다. 다만 aprove를 한 번에 하나씩만 돌리기 때문에 시간을 약 4시간 잃었다(처리량 시간당 1.37개).

### 4.4 합류성
시작하지 않았다.

## 5. 원래 지시에서 벗어난 점과 주의할 점
1. **도구 해시가 다르다** (이 서버의 도구로 측정한 결과에만 해당).
   - NaTT.exe `7bda6e08…`(기대 `da1e2caa…`), nti.jar `b7ca40d1…`(기대 `e62e5105…`).
   - 둘 다 이 서버에서 고정 소스를 빌드했다. NaTT 2.3은 opam 체크섬, nti는 88a47f9 tarball을 검증했다.
   - 원 서버도 11-04와 11-25 사이에 같은 두 파일을 다시 빌드해 해시가 바뀐 적이 있다.
   - aprove.jar, natt++, mint, muterm은 metadata.json과 같다.
2. z3는 5.0.0 릴리스 바이너리를 썼다. 11-04 기록 `e583c418…`와 맞는 릴리스는 찾지 못했다. z3는 metadata.json artifacts에 들어 있지 않다.
3. aprove `runme`는 문서화된 형태로 다시 만들었다(sha `cfb22cb2…`, 11-04 기록은 `e7c58988…`). 내용은 `exec java -jar aprove.jar -u cli -t $2 -p plain -m wst $1`이고, tools/z3를 PATH에 넣었으며 -Xss는 없다.
4. Java는 Ubuntu openjdk 25.0.5.1+2-1~24.04.1이다. 논문 config에는 JAVA_HOME만 기록돼 있고 빌드 버전은 없다.
5. 실행 일치 summary.json의 `git_commit`은 하네스 worktree HEAD인 d0171415로 찍힌다. 실행한 바이너리가 69145b19라는 것은 binary_sha256으로 확인했다.
6. 변경 집합의 첫 계산 시도는 폐기했다. `make test`가 main.exe를 release 프로필로 덮어써서 빌드 프로필이 섞였기 때문이다. 이후 모든 단계는 dev 빌드의 고정 사본만 썼다.
7. 종료성 nattpp는 중단 시점의 메모리가 논문의 약 3배다. 감시가 host에 남은 메모리를 기준으로 동작하므로 서버 메모리 차이로 보인다. 이 서버에서는 확인하지 않았다.
8. 합류성은 원래 지시대로 `confluence_launch.py` 기본값을 쓴다: direct CRC, 정규화 없음, 검사당 1800초, 외부 2400초. 논문의 합류성 스냅샷(confluence-2026-12-07-204454)과는 방법이 다르므로, 비교할 때 이 점을 밝혀야 한다. 그 스냅샷은 다음과 같았다.
   - 정규화 사용, job_wall 9000
   - 번역기 2b913d6c
   - 828작업 중 228만 끝난 부분 결과

## 6. 미해결
- 종료성 501쌍과 합류성 전체(아래 7절)
- 69145b19 커밋 메시지의 주장인 "인터프리터는 통과하지만 실행이 멈추던 15개 프로그램"은 d3c94122로 돌린 실행 일치와 대조하지 않았다. 69145b19에서는 인터프리터 통과 1239개가 모두 MATCH다.
- 인터프리터 미해결 프로그램 3개(TIMEOUT 2, ERROR 1)와 PARSE_ERROR 29개
- 원출력은 측정 서버에만 있다. 필요하면 사용자가 옮겨야 한다.
  - `/work/runs/remeasure-69145b19/archives/changeset-raw.tar.gz`: sha256 `05be1f15cc1ce320e324639ab9a96eed3848b87dab12d263665f401b4fe91e6b` (368 MB)
  - `/work/runs/remeasure-69145b19/archives/validation-raw.tar.gz`: sha256 `bbeefa9b2a64e2a271469d095c3bb447146c96b0209fd9142c7702f4dd3370f6` (48 KB)
  - `/work/runs/remeasure-69145b19/archives/termination-raw.tar.gz`: sha256 `9750d8928a5f91d54478dcf3e20d3c94cdcc21c93397945d3e726d061442387f` (51 MB, 실행 디렉터리 전체와 proofs)

## 7. 원 서버에서 이어서 할 일
원래 지시의 조건은 그대로다.
- 시간은 KST로 적는다.
- 단계마다 새 결과 디렉터리를 만든다. 기존 측정 디렉터리를 이어 쓰거나 덮어쓰지 않는다. `termination/`은 이 서버의 부분 결과이므로 그대로 둔다.
- TIMEOUT과 MAYBE는 미증명으로만 기록한다. RESOURCE_LIMIT는 도구 판정과 따로 센다.
- 단계는 직렬로 진행한다: 종료성 → 합류성.
- 결과는 `remeasure/69145b19`의 `paper/data/remeasure-69145b19/<새 디렉터리>/`에 커밋한다.

1. **브랜치 확인.** `git fetch origin remeasure/69145b19` 후 각 README.md를 읽는다.
2. **69145b19 빌드.** new-rewrite 69145b19를 dev 프로필로 빌드하고(`make exe`) 고정 사본을 만들어 sha256을 기록한다.
   - `make test`는 `--profile=release`로 `_build/default` main.exe를 덮어쓴다. 사본은 `make exe` 직후에 떠야 한다.
   - 빌드 환경이 달라 sha256은 39914de4와 다를 수 있다.
3. **분석 입력 대조(권장, 수 분).** 그 빌드로 112심볼의 slice와 TRS를 뽑아 `changeset/changeset.tsv`의 `slice_sha256_new`, `trs_sha256_new`와 비교한다.
   - 명령은 4.1과 같다. 명세 파일 순서는 논문 config.json에서 `--all` 뒤에 오는 순서다.
   - 모두 같으면 측정 대상 입력이 이 서버와 바이트 단위로 같다는 뜻이다.
4. **종료성.**
   - **권장: 112심볼 × 6도구(672)를 원 서버에서 처음부터 측정한다.**
     - 원 서버의 도구는 metadata.json 해시와 맞으므로, 서버와 도구 빌드를 섞지 않을 수 있다.
     - 시간은 한 번에 하나씩 도는 aprove가 정한다(112 × 약 1805초 ≈ 56시간 이상). 남은 aprove 93개만 돌려도 아끼는 시간은 약 9시간뿐이다.
     - 이 서버의 171행은 교차 확인 자료로만 쓴다.
   - 대안: remaining.tsv의 501쌍만 측정해 합친다.
     - `termination_full.py`는 모든 도구에 같은 symbols 목록을 쓰므로, 도구별로 실행을 나눠야 한다.
     - natt와 nti는 두 서버의 빌드가 섞인다는 점을 적어야 한다.
   - 설정: 논문 `paper/data/2026-12-06-134552/config.json`에서 symbols(termination-symbols.txt, 논문 순서), CPU 슬롯, 경로, 메모리 여유만 바꾼다. 나머지는 그대로다.
     - 1800초 / 2400초
     - 슬롯 6개 × CPU 4개, aprove 동시 1개
     - aprove와 nti에 `JDK_JAVA_OPTIONS=-XX:ActiveProcessorCount=4`
     - CLI는 `verify termination`
   - 이 서버에서 쓴 생성 스크립트: `termination/scripts/prepare_termination.py`
     - 인자: `run --base-config --binary --spec-root --symbols --sizes(verify slice --list-symbols 출력) --harness(eval/sweeps) --tools-root --cwd --java-home --git-commit --harness-commit`
     - CPU 토폴로지가 논문과 다르면 거부한다.
   - 완료 조건: 112 × 6 = 672행
5. **합류성.** 종료성 실행이 끝난 뒤 시작한다.
   - `start`는 원본 실행 상태가 complete, deadline_reached, interrupted 중 하나여야 진행한다. `stopped`인 실행은 원본으로 쓸 수 없다.
   - 명령:
     ```
     python3 -B eval/sweeps/confluence_launch.py prepare <새 run> --source <종료성 run> --binary <69145b19 빌드>
     python3 -B eval/sweeps/confluence_launch.py start   <새 run> --source <종료성 run> --binary <69145b19 빌드>
     ```
   - Maude와 MFE가 하네스 저장소의 tools 아래에 없으면 `--maude-bin`과 `--mfe-dir`을 준다.
   - `--normalize`는 쓰지 않는다.
   - 그룹 수는 68개로 예상한다(4.1). launcher가 slices.tsv로 직접 계산하므로, 결과 행 수가 groups.json의 그룹 수와 같은지 확인한다.
6. 단계마다 README에 다음을 적는다:
   - 시작·종료 KST
   - 서버 한 줄: hostname, CPU, 논리 코어, 메모리
   - 변경 집합 크기 112
   - 69145b19 빌드 sha256
   - 원출력 tar.gz 경로와 sha256
