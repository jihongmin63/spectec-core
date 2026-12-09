# 합류성 전용 생성자-head guard 보충

2026-12-08 KST. 기준 `3fd2bc98be04cc66adcdc81541cc660db4792a9e`.
사용자 요청의 구현·재측정 범위에서 진행하며 커밋하지 않는다.

## 설계와 의미

공통 `Rewrite.compile ~target:Analysis`, 종료성 proof_surface/unravel,
native 실행을 유지한다. `Confluence_surface.prepare ~spec analysis`만 별도로
합류성 시스템을 만든다. `To_mfe.analysis_signature`가 실제 선언하며 ctor로
표시하는 각 (symbol, arity)에 `isStuckHead(C(x1,...,xn)) -> false`를 추가한다.
원 규칙은 순서와 객체를 보존한 prefix다. 임의 ruleless symbol은 constructor가 아니다.
같은 선언 복구기를 CRC 방출과 sorted certificate가 사용한다.

접근 비교: 실행의 defined-head -> true와 owise 복사는 배제한다. 일반 rewrite
문맥에서는 f -> C일 때 guard(f) -> true와 guard(f) -> guard(C) -> false가
갈라진다. 재귀적 value 검사는 head guard보다 강하고 이번 변경 범위를 넘는다.
생성자별 false만 추가하면 guard가 증명하는 것은 생성자 head 도달이다.
C(loop)는 통과하지만 최종 값은 아니다. 실패·순환 호출의 미해결 guard는 전체
Unmatched의 증거가 아니다. 최소 증인: `_test/confluence-stuckhead-20261208/head-probe*`.

정렬/슬라이스: 전체 Analysis 선언에서 보충 목록을 한 번 결정하고 slicing 전에
붙인다. guard 없는 slice는 보충 규칙을 포함하지 않는다. CRC 정규화가 새 guard를
만들어도 같은 전체 보충 목록을 재사용한다. 기존 정규화의 join/binder 변경은
별도 조건부 분석 결과이며 보충만으로 정당화되지 않는다.

sorted 실험은 명시적인 confluence 모드에서만 같은 보충 시스템을 선택한다.
source 안내는 원 규칙 번호를 유지하며 보충 규칙은 일반 탐색으로 발견한다.
독립 replay도 같은 선택을 재생성하고 규칙·정렬 digest를 대조한다. 종료항은
전체가 ground constructor여야 한다. 성공 증인/다른 값/후보 실패/전체 거부는
구분하고 join 조건과 raw 패턴 소비의 의미 보존 공백을 해결했다고 주장하지 않는다.

## 구현 계획

> 실행: 이 세션에서 직접 구현하고 마지막에 독립 코드 리뷰를 받는다.
> 스택: OCaml/dune, Maude/MFE, Python 직렬 측정.

- [x] `test_confluence_surface.ml`: 정상·실패·직접 순환·반복·중첩 constructor,
  잘못된 sort와 알 수 없는 symbol, 원 규칙 prefix/정규화/slicing, 독립 certificate.
  먼저 guard가 해결되지 않는 실패를 확인한 뒤 보충 API를 연결한다.
- [x] `confluence_surface.ml/.mli`, facade: 선언된 ctor만 추가. CRC CLI 및
  `rewrite --confluence` 출력/크기 조회를 연결한다. 공통 Analysis API는 변경하지 않는다.
- [x] `interp_guided_experiment.ml`: 명시적 confluence target 선택을 config/manifest에
  저장한다. sorted 구성과 replay만 바꾸고 raw/start/provenance는 Analysis에서 만든다.
- [x] 변경 전 바이너리와 raw 규칙 목록·순서·TPDB·시작항 및 Analysis/native 출력을
  비교한다. 기존 rewrite 시험과 보충 회귀/변조 검증을 실행한다.
- [x] 작은 CRC slice를 같은 예산으로 전후 비교한다. 신규 규칙/시간/RSS/첫 의무와
  원본 출력 보존. empty→typedef→action→routing 순으로 짧은 case study와 독립 replay.
- [ ] 새 디렉터리에서 전수 CRC를 직렬 실행한다. (시작 완료, 전체 종료 대기) 매 slice에서 공유 flock을 해제하고
  spec·모집단·바이너리·규칙 revision 차이 기록. 이전 행은 섞지 않는다.
- [x] 최신 논문 3.3과 경로 도식의 별도 patch 생성. 공유 논문에 적용하지 않는다.

제약: `TZ=Asia/Seoul`, `/tmp/spectec-execution-agreement-heavy.lock`, CPU 6,7,22,23,
빌드 -j2, 각 child group RSS/time 상한 및 cgroup 여유 확인, 단계 progress 파일.
기존 stop.request/측정/다른 worktree/공유 논문은 보존한다. 추가 실행 보충이나
native 위임·raw 변경·다른 작업 중단·브랜치 병합은 요청 범위에 없다.

리뷰 초점: constructor arity의 누락; 정의가 있는 명목상 ctor 제외; 정규화가 새로
만드는 guard; slice별 signature 축소; 성공 증인에서 잘못된 최종 값 허용.

## 2026-12-08 측정 결과 (KST)

<!-- current-audit:start -->
### 최근 완료 결과 감사

2026-12-09 13:06 KST 기준 **286/828그룹 완료, 전수 측정 미완료**.

- CRC YES 260개: base 259개, normalized 1개. 이 중 MFE의
  sort-decreasing 보고는 217개, 미해결 정렬 의무가 남은 결과는 43개다.
  어느 쪽도 이번 집계만으로 부가 조건을 갖춘 합류성 증명으로 분류하지 않는다.
- 완료된 실제 MFE 입력 323개에서 guard 사용과 보충 여부를 확인했다.
  보충식이 있는 30개(base 13개, 정규화 17개)의 보충식·관련 operator·필요 sort 및
  유지된 기존 sort 사이의 subsort 경로 감사가 통과했다.
  정규화의 `CrcKeep` 보조 sort는 별도 기록한다.
- 최근 완료 그룹 `$dom_map_typeId_infer`는 TIMEOUT이다.
  base 700규칙과 정규화 702규칙 모두 보충식 695개를 포함하며 CRC 의무는 출력되지 않았다.
  wall 3,604.54초, 최대 표본 RSS 1,549,316,096 bytes다 (`completed-case-0285.json`).
- 누적 job wall 68,086.79초와 시작 전 잠금·메모리 대기
  1,669.49초를 분리했다. 진행 중인 job은 이 집계에서 제외한다.

근거는 새 스윕 디렉터리의 `sort-obligations-audit.json`,
`completion-inputs-audit.json`, `costs-audit.json`이다. 아래 날짜별 수치는 당시의
중간 스냅샷이며, 전체 종료 후 마지막 감사를 다시 수행해야 한다.
<!-- current-audit:end -->

구현과 초기 실험을 완료했고 아래 새 전수 측정은 **진행 중**이다. 커밋하지 않았다.
최종 스냅샷과 검증 자료는 이 작업 트리의
`_test/confluence-stuckhead-20261208/`에 있다. 최초 실행의 플러그인 로딩 실패와
리뷰 전 보고는 보존했지만 결과 근거로 사용하지 않는다. 유효한 raw 비교와
case study는 `reviewed/`, 최종 규칙은 `final-snapshot/`을 사용한다.

### 규칙·정렬 계약과 불변성

- 공통 Analysis 38,691규칙 → 합류성 보충 39,386규칙: **695규칙 추가**.
  선언된 constructor의 (symbol, arity)마다 하나이며 `true`/`owise`는 없다.
- `Program_ok`의 공통 slice 28,845규칙 → 보충 slice **29,540규칙**.
  base CRC 모듈 `final-snapshot/program-ok.maude`와 네 sorted case의 동일 계약:
  규칙 digest `8ae840e5c82798634f877cdc1deb2935`, 정렬 digest
  `cd7519d9af659e891b52fc062f851ebe`. `final-contract-check.json`에 대조 결과가 있다.
  CRC 정규화 재시도는 같은 695개 보충 목록과 전체 signature를 사용하지만,
  정규화한 별도 규칙 집합을 검사한다. 이번 실행 case study는 base slice만 사용한다.
- 기준 커밋에서 만든 `baseline-guided.exe`와 보충 모드의 **네 입력 모두**
  `rules.tsv`, `proof.trs`, `start.term`, `provenance.jsonl` 바이트가 같다.
  raw는 38,746규칙이며 각 파일 SHA-256은 `reviewed/raw-invariance.json`에 있다.
  원 작업 트리의 미커밋 raw 구현은 가져오지 않았다.
- 기준/새 바이너리의 공통 Analysis Maude 출력 SHA-256은 모두
  `d1566cdb4bd868dd42130009a0368f95308d49df58cf6d9490d3505ce975623c`,
  native 출력은 모두 `aa3d57e8c28eaf5ad857bf41517bc7d96cbc085c5ef0bdb22aaa43d6793c0f44`.
  최종 재빌드 후 전체 스냅샷도 초기 측정본과 바이트가 같다.
- `dune runtest --root . -j 2 spectec/test/rewrite` 통과. 새 회귀는 정상 계산,
  실패한 매칭, 직접 순환, 리스트 반복, 중첩 constructor, 잘못된 sort/미선언 symbol,
  slice/정규화, 여러 tuple arity, 전체 predicate domain 유지와 독립 certificate
  재검증을 포함한다. 기존 드라이버의 별도 프로세스 변조 시험 14개도 통과했다.
- 리뷰에서 의무 번호가 slice 번호를 전체 규칙 번호로 잘못 기록하던 부분을 고쳤다.
  이제 `confluence_rule`과 `analysis_rule`을 구분하고 추가 규칙에는 source를 꾸미지 않는다.
  빈 verdict 행, 관찰 전 새 세션 고아 자식 회수, MFE 원본 보존도 수정했다.
  `resource-check/`에서 고아 자식 회수와 process 시간 제한을 실제로 검증했다.

### 실행 case study

순서: empty → typedef → action → routing. 각 탐색 예산은 **target별 2초**,
최대 500,000 states. interpreter 기록은 sorted 후보 순서만 안내하며 최종 항은
독립 checker가 규칙/정렬/양쪽 forward join을 검증한다. 비교 단계도 증인을 다시 확인한다.
최초 순수 Analysis의 empty는 `isStuckHead($empty_typingContext)=false`에서
`UNRESOLVED`; 보충 뒤에는 검증된 증인이 생겼다 (`reviewed/empty/pure-2`와 `guided-2`).

| 입력 | 보충 sorted | sorted 탐색 s / steps | 불변 raw | raw 탐색 s / steps |
|---|---|---:|---|---:|
| empty | MATCH_FOUND, 독립 replay, interpreter 값 일치 | 0.0824 / 7 | MATCH_FOUND, 독립 replay, 값 일치 | 0.0014 / 25 |
| typedef | UNRESOLVED | 0.0051 / — | MATCH_FOUND, 독립 replay, 값 일치 | 0.0026 / 126 |
| action | UNRESOLVED | 0.0038 / — | MATCH_FOUND, 독립 replay, 값 일치 | 0.0054 / 185 |
| routing | UNRESOLVED | 1.8821 / — | TIME_LIMIT | 2.0001 / — |

작은 입력은 빈 파일, `typedef bit<8> Byte;`, `action a() { ; }`이며
`_test/confluence-stuckhead-20261208/inputs/`에 있다. routing은
`spectec/testdata/interp/p4/p4c/p4_16_samples/basic_routing-bmv2.p4`, include는 같은
corpus의 `includes/`를 사용했다. 입력/명세/include hash는 각 bundle manifest에 있다.

비용은 탐색만의 숫자와 분리한다. interpreter 수집+가이드 export wall/RSS는
empty 16.49s/5.14GiB, typedef 16.63s/5.14GiB, action 16.59s/5.14GiB,
routing 56.94s/8.35GiB다. 보충 후 construct 프로세스 전체 wall/RSS는 각각
7.63s/0.41GiB, 7.28s/0.37GiB, 7.31s/0.39GiB, 37.30s/7.73GiB다.
empty sorted 독립 replay는 wall 7.01s/0.37GiB, raw replay는 약 5.1s다.
export와 construct의 시점별 비용 및 누적 자식 RSS는 `process.json`, 내부 단계별
시간은 `export.json`/`construction.json`에 분리되어 있다. RSS는 100ms 표본의
동시 프로세스 RSS 합계이며 엄밀한 커널 최대치나 메모리 예약량은 아니다. export는 180초/12GiB,
construct는 120초/작은 입력 8GiB·routing 12GiB의 외부 제한을 사용했다.

세 비어 있지 않은 sorted 입력의 첫 구체적 의무는
`$flatten_p4program`의 `UNSUPPORTED_SORT_CHANGE`다. 공통 Analysis 규칙 13868
(보충 slice 6804, typedef source call 6)은 다음 형태다:

```
$flatten_p4program(variant_p4program_anon_2(p4program, declaration))
 -> cat($flatten_p4program(p4program), cons(declaration, nil))
```

복구된 signature는 `$flatten_p4program : P4program -> List`,
`cat : Text Text -> Text`, `List < Text`다. 우변의 `Text`는 좌변 결과 `List`의
subsort가 아니므로 현재 checker의 sort-decreasing 단계 범위를 넘는다.
이 선언/검증 범위 문제는 이번에 바꾸지 않았다. 상위 guard의
`UNRESOLVED_JOIN`은 이 실패가 전파된 기록이며 empty-context guard가 다시
정의되지 않았다는 뜻이 아니다. 원본 항과 올바른 규칙 번호는 case별
`sorted-obligations.json`, 간결한 연결은 `obligation-summary.json`에 있다.

`MATCH_FOUND`는 이 입력의 도달 가능한 constructor 결과에 대한 성공 증인이다.
`DIFFERENT_FOUND` 탐지/독립 replay 경로는 구현되어 있지만 이번 네 입력에서 다른 값의
증인은 관측하지 않았다. 실패한 후보·bounded search 미해결·TIME_LIMIT는 전체
Unmatched나 비합류성 증명이 아니다. 전체 거부 증명은 지원하지 않는다.
`some(loop)`의 guard는 통과해도 최종 constructor 정상형 검사는 통과하지 않는다.
join 조건과 raw의 방향성 패턴 소비 사이의 의미 보존 공백은 여전히 남아 있다.

### 동일 조건의 작은 CRC 비교

기준/새 바이너리, 같은 명세, 같은 capture wrapper, CPU 6,7,22,23,
검사당 15초, 프로세스 RSS 8GiB 제한. 각 행의 CLI 초는 base와 정규화 재시도를
합한 checker 시간이며 wall은 번역과 관리 비용을 포함한다.

| slice | 규칙 전→후 | CRC 전→후 | CLI s 전→후 | wall s 전→후 | 최대 RSS MiB 전→후 |
|---|---:|---|---:|---:|---:|
| `$ctk_of_typedExpressionIR` | 1→1 | YES→YES | 1.0→0.9 | 2.23→3.06 | 418.6→419.5 |
| `$empty_store` | 2→697 | YES→TIMEOUT | 0.9→31.9 | 2.22→33.93 | 423.2→443.7 |
| `$callableId_IR` | 4→699 | YES→TIMEOUT | 1.0→31.9 | 2.33→34.09 | 408.9→442.9 |
| `$join_text` | 13→13 | YES→YES | 1.0→1.0 | 2.43→3.15 | 436.7→439.1 |

보충된 두 slice는 base 및 정규화 시도 모두 `Introduced module SPEC`/CRC 시작까지
도달하지 못했다. 따라서 **첫 critical-pair 의무는 아직 출력되지 않았다**.
보충으로 입력이 약 182–183KB가 되었고 모듈 적재 단계에서 예산을 썼다.
정규화 입력은 각각 698/701규칙이다. 실제 미해결 pair가 확인됐다고 주장하지 않는다.
`$join_text`는 전후 같은 사용 전 binding 경고를 출력하지만 CRC는 YES다.
원본 MFE 입력/출력/stderr는 `reviewed/crc-*/mfe/<pid>/`에 남겼다.
capture는 출력 파일마다 128MiB까지만 보존한다. 정확히 그 크기의 파일은 잘린
출력으로 취급해야 한다(현재 frozen wrapper의 SIGKILL 경로에서는 `.truncated`
표시가 누락될 수 있다). 초기 작은 비교에서 이 상한에 도달한 파일은 없다.
이 작은 비교만으로 guard 보충의 대규모 합류성 결과를 예측하지 않는다.

### 새 전수 측정과 이전 측정의 차이

새 실행 디렉터리:
`/root/spectec-core/sweeps/confluence-stuckhead-30m-20261208-173653`.
2026-12-08 17:36:53 KST 시작. 결과/진행 파일은 `results/results.tsv`,
`results/progress.json`, job별 `progress.json`/`process.json`이다.
현재 실행은 독립 프로세스로 계속 진행하며 이 문서의 초기 결과와 섞이지 않는다.

- 명세 103개는 이전 sweep의 사본과 바이트가 모두 같다. 모집단 1,020심볼과
  828개 동일-slice partition도 같다. 대표 심볼/실행 순서는 새 규칙 수로 정했다.
- 이전 binary revision은 `569018731c6a22919237baf57bbfb4f460816421`, 이번 기준은
  `3fd2bc98be04cc66adcdc81541cc660db4792a9e` + 이 미커밋 패치다.
  규칙 revision이 다르므로 이전 결과와 섞거나 단일 변인 전후 자료로 쓰지 않는다.
  이번 작은 비교만 같은 기준 커밋의 before/after 바이너리를 사용한다.
- 전수 checker 예산 1,800초는 유지한다. 이번에는 병렬 6개 대신 **직렬 1개**,
  누적 자식 RSS 8GiB, cgroup 추가 여유 2GiB, 프로세스 wall 8,280초
  (기존 9,000초), affinity 6,7,22,23이다. 매 slice마다 공유 flock을 해제하고
  1.1초 양보한다. 다른 solver/Rocq 작업을 중단하지 않는다.
- `source.json`에 이전/현재 binary 및 Maude/MFE/명세 hash, 자원 정책을 기록했다.
  `bin/`, `spec/`, `driver/`, `code/`, `surface/`에 재현 자료를 고정했다.
  새 `results/`는 빈 디렉터리에서 시작했고 이전 행은 0개 가져왔다.
- 기존 sweep은 재개하지 않았다. 기존 stopped 상태, 414/828 결과,
  `stop.request`, 원 작업 트리와 공유 논문 미커밋 변경을 보존했다.
- 새 작업 중지가 필요하면 **새 실행의** `results/stop.request`를 만들면 현재
  slice 종료 후 멈춘다. 기존 stop 파일을 지우거나 옮기지 않는다.

CRC YES는 checker 판정이다. 특히 출력이 locally-confluent라고 말하는 경우,
보충된 동일 시스템의 종료성 및 필요한 order-sorted 부가 조건을 별도로 충족해야
합류성 증명으로 올릴 수 있다. 공통 Analysis의 raw 종료성을 보충 시스템의
종료성으로 그대로 전용하지 않는다. normalized YES도 base로의 정당한 전달이 필요하다.

### 논문 패치와 재현

`paper-patches/20261208-stuckhead/pipeline-3.3.patch`는 최신 공유 논문의
3.3장 및 `translation-row-b.tex` 도식만 바꾸는 별도 패치다. `before/after`와
기준 SHA-256, 도식 PDF를 함께 제공한다. 공유 논문에는 적용하지 않았으며
`git apply --check`와 사본에서의 LaTeX 빌드/도식 육안 검사를 수행했다.
4.2장 결과를 이번 숫자로 덮어쓰지 않았다.

범위 내 검증 명령과 실행 인자는 각 `command.json` 및 다음 드라이버에 남아 있다:
`initial.py`(초기 export), `followup.py`(유효한 baseline/보충 비교),
`pure_case.py`, `final_verify.py`, `start_sweep.py`.
새 스윕은 frozen `driver/measure_confluence.py sweep`으로 실행한다.
측정을 다시 할 때는 새 결과 디렉터리를 사용하며 기존 컬럼 일부를 갱신하지 않는다.

### 전수 중간 체크포인트

2026-12-08T17:43:04.672308+09:00 기준 87/828개 결과, {'YES': 85, 'MAYBE': 2}.
첫 실제 미해결 의무는 `ExternFunctionCall_eval` (`results/jobs/0050`)의
조건부 self-overlap이다. 같은 외부 호출 결과가 두 tuple에 join할 때 그 두 tuple의
joinability를 CRC가 요구한다. 다음 `ExternMethodCall_eval`도 같은 형태다.
둘 다 sort-decreasing 메시지를 출력하며, 이 미해결 의무를 비합류성 반례로
해석하지 않는다. 원본 출력과 정확한 조건은 해당 job의 `mfe/*/stdout.log`에 있다.

### 집계 및 완료 감사 보강

2026-12-08 17:47 KST. `actual-normalized-supplement-check.json`에서 실제 MFE
입력을 대조했다. 전체 보충 시스템, Program_ok base, 작은 두 slice의 base/정규화
네 입력 모두 695개 보충식이 변수 sort를 포함해 동일하다.

새 실행 디렉터리의 `SUMMARY.md`, `summary.json`, `summary-by-symbol.tsv`는
독립 보고 프로세스가 30초마다 갱신한다. 각 행을 고정된 group/symbol/규칙 수 및
job process.json 비용에 대조하며, 전체 행과 최종 progress가 갖춰져야 완료로
표시한다. 원 심볼 1,020개와 검사 그룹 828개, base YES와 normalized YES를
구분한다. 바이너리·명세·모집단 해시도 재검증했다. 보고기는 solver를 시작하거나
중단하지 않으며 frozen 측정 드라이버와 규칙은 그대로다.

base query 기준 모집단은 보충으로 규칙이 늘어난 428그룹과, base 규칙이 그대로인 400그룹이다.
작은 순서로 진행하므로 초기 YES 비율을 보충된 그룹의 결과로 해석하지 않는다.

정규화 재시도는 위 base 집계와 별도로 보충 규칙을 도입할 수 있다. 실제 전수
job `0247`의 `$callable_externMethod`는 base 55규칙/보충식 0개에서 MAYBE가
나온 뒤, 첫 정규화 입력이 750규칙/보충식 695개가 됐다. 따라서 base 400그룹을
정규화까지 포함해 보충의 영향을 전혀 받지 않는 집단으로 해석하면 안 된다.
이 재시도의 실제 입력은 `results/jobs/0247/mfe/3258909/input.maude`에 있다.

2026-12-08 18:29:33 KST, 이 첫 정규화 재시도가 1,800초 검사 제한을 소진하고
다음 단계로 넘어갔다. 첫/둘째 입력 파일 시각 차이는 1,801.01초이며, 첫 실행은
module 도입과 CRC 선택 메시지까지 출력했지만 CRC 검사 머리글과 의무는 출력하지
않았다. CPU 시간이 계속 증가했음을 `verified-waits.jsonl`로 확인했으므로 이 시간을
임계쌍 검사 시간이나 교착으로 단정하지 않는다. 두 재시도 입력은 SHA-256
`ad65643adc278d667fb16ff99b6d52f68ce9d1cce263f0802821a74643339377`로 동일하다.
기존 ladder의 중복 비용도 포함해 측정하며 실행 중인 정책은 바꾸지 않았다.
전환 증거는 새 실행 디렉터리의 `normalized-retry-transition-0247.json`에 있다.

둘째 재시도에서는 module 도입 메시지가 18:35:57.887–18:36:32.892 KST 사이에
관측됐다. 입력 저장부터의 경계는 384.64–419.65초이며, 순수 parser 실행 시간을
직접 계측한 값은 아니다 (`module-introduction-window-0247.json`). 첫 도입 확인 때
CRC 머리글/의무는 여전히 없었다. 여기서 1,800초는 최초 MFE prompt 뒤의 module
parse + CRC + ChC 전체 예산이고, MFE 초기 로드는 별도 240초 상한을 가진다.

2026-12-08 18:59:36 KST, job `0247`은 `YES (normalized:rebind)`로 완료됐다.
둘째 750규칙 입력도 제한을 소진한 뒤, 셋째 `rebind` 입력은 56규칙/보충식 0개가
되었고 CRC가 모든 임계쌍의 join, local confluence, sort-decreasing을 보고했다.
앞선 두 정규화 입력은 입력뿐 아니라 최종 출력도 바이트가 같다. 전체 프로세스
wall은 3,608.69초, 표본 합산 RSS 최대는 1,605,246,976 bytes이다.
`completed-case-0247.json`에 단계별 입력·출력 해시와 판정을 묶었다. 이는 정규화
입력에 대한 CRC YES이며, base로의 합류성 전달이나 종료성 증명이 아니다.
이 시점 누적 248/828그룹은 base YES 240, normalized YES 1, MAYBE 7이다.
다음 slice 전에 공유 잠금이 해제됐고 다른 case study 검증이 잠금을 잡았음을
`/proc/locks`의 실제 소유 프로세스로 확인했다. 이번 스윕은 잠금을 기다리며 유지한다.

2026-12-08 20:08:00 KST, job `0253` `$init_`은 MAYBE로 완료됐다. base 77규칙에서
`sub(n,bone)`이 서로 다른 변수에 바인딩되는 조건부 self-overlap이 남았다.
첫/둘째 정규화는 동일한 772규칙/보충식 695개 입력으로 각각 1,800초 제한을 소진했고,
셋째 `rebind` 입력은 78규칙/보충식 0개에서 `nil = crcu0(bzero, crck0(bzero))`
의무를 남겼다. 마지막 입력은 sort-decreasing으로 보고됐지만 CRC YES는 아니다.
전체 wall은 3,612.20초, 표본 합산 RSS 최대는 1,532,510,208 bytes이다.
`completed-case-0253.json`에 의무 원문, 입력·출력 해시, 단계별 증거를 보존했다.
정규화 입력의 미해결 의무를 원 시스템의 비합류성 반례로 해석하지 않는다.

2026-12-08 20:14:59 KST, job `0260` `$bin_eq`는 기본 검사 중 `RSS_LIMIT`으로
종료됐다. wall 320.59초, 표본 합산 RSS 최대 8,591,831,040 bytes로 설정 한도
8,589,934,592 bytes를 넘었다. 해당 CLI·캡처 wrapper·Maude 프로세스가 모두
정리되고 다음 slice로 진행했음을 확인했다. 실제 입력은 보충 전후 모두 212규칙이며
보충식은 0개다. module 도입 뒤 CRC 머리글/의무가 출력되기 전에 한도에 도달했으므로,
이 비용을 새 695개 보충식 탓으로 단정하지 않는다. 한도는 CLI job 전체에 적용되어
후속 정규화 재시도도 실행되지 않았다. `completed-case-0260.json`이 입력·출력 해시,
정책, 정리 증거를 담는다. 이 행은 CRC MAYBE와 별도인 자원 제한에 따른 미증명이다.

job `0264` `$flatten_namedExpressionList`의 base CRC는 2026-12-08 20:40 KST에
모든 임계쌍의 join과 local confluence를 보고했지만 sort-decreasingness 의무를
남겼다. 첫 의무는 `cat($flatten-namedExpressionList(...), cons(..., nil)) : List`다.
따라서 CRC YES라는 문자열만으로 이 입력의 합류성 증명을 주장할 수 없다.
`crc-sort-obligations-0264.json`은 해당 단계의 실제 의무 원문과 입력 해시를 보존한다.
ChC도 끝난 최종 행은 YES/YES이며, wall 889.44초, 표본 합산 RSS 최대
3,440,345,088 bytes다. 최종 행의 성공과 남은 22개 정렬 의무를 함께 기록한다.

2026-12-08 20:47 KST의 완료 265/828그룹을 대상으로 CRC YES 전체의 정렬 의무를
별도 감사했다. CRC YES 254개 중 216개에는 MFE의 sort-decreasing 보고가 있고,
38개에는 미해결 sort-decreasingness 의무가 남아 있다. 예를 들어 `$concat_text`의
`cons(x:Val, cat(xs:List, ys:Text)) : Text` 의무도 CRC YES와 함께 출력됐다.
이는 중간 스냅샷이며 전수 비율로 해석하지 않는다.

`sort-obligations-audit.json/.tsv`는 결과 행·모집단·process 비용을 대조하고,
base YES는 첫 입력, normalized YES는 성공한 마지막 입력의 MFE 원문과 해시를
연결한다. 줄바꿈, 정렬 보고 부재, 출력 잘림의 분류 경계를 검사했다. 128 MiB
캡처 상한 또는 잘림 표지가 있는 출력은 정렬 의무 해소로 분류하지 않는다.
`reporting/audit_sort_obligations.py <새 스윕 디렉터리>`로 다시 감사할 수 있다.
이 감사는 정렬 의무에 관한 MFE 출력 증거이며, sort-decreasing 보고가 있더라도
종료성·나머지 order-sorted 조건·정규화 결과의 base 전달을 증명하지 않는다.
측정 드라이버나 입력 규칙을 바꾸지 않는 독립 보고 자료다.

같은 265그룹의 실제 MFE 입력 286개도 별도로 감사했다 (20:52 KST).
base 입력의 규칙 수와 보충 수가 모집단과 일치하며, guard를 사용하는 모든 입력에
보충 정의가 있다. 보충이 포함된 네 정규화 입력은 695개 식의 typed variable과
관련 operator 선언 696개가 고정된 전체 시스템과 정확히 같다. 이 시점까지는
base에서 보충을 쓰는 첫 그룹(index 273)에 도달하지 않았으므로, 뒤의 전체 검사는
완료 시 다시 수행해야 한다. `completion-inputs-audit.json`에 모든 입력 해시를,
`reporting/audit_completion_inputs.py`에 재현 명령을 남겼다. frozen surface와
최종 snapshot의 해시도 일치했다. 이 대조는 보충식·정렬의 일관성 검사이며,
의미 보존이나 합류성 증명이 아니다.

2026-12-08 21:12:24 KST, job `0265` `$flatten_realTypeArgumentList`가 base YES/YES로
완료됐다. 보충 전후 모두 619규칙이며 보충식은 0개다. MFE는 local confluence와
함께 33개 sort-decreasingness 의무를 남겼다. 첫 의무는
`cat($flatten-realTypeArgumentList(...), cons(..., nil)) : List`다.
wall 895.11초, CLI checker 892.8초, 표본 합산 RSS 최대 3,515,703,296 bytes다.
`crc-sort-obligations-0265.json`에 의무 원문·해시·최종 행·자식 프로세스 정리를
연결했다. 앞서 메모리 여유를 기다리다가 같은 감독 프로세스가 20:57 KST에 자동으로
시작했으며, 재시작이나 다른 작업 중단은 없었다 (`memory-wait-resumed-0265.json`).
프로세스 wall에는 시작 전의 잠금·메모리 대기가 포함되지 않는다.

21:13 KST 재감사 기준 266/828그룹 중 CRC YES는 255개이며, 이 중 MFE의
sort-decreasing 보고는 216개, 미해결 정렬 의무가 있는 결과는 39개다.
완료된 MFE 입력 287개에서 보충 규칙·정렬 선언 감사도 통과했다. 위 두 감사
JSON/TSV는 이 시점으로 갱신했으며, 전수 완료 시 다시 확인해야 한다.
논문 패치 기준 두 파일의 현재 해시도 그대로이고 `git apply --check`가 다시
통과했다 (`paper-current-source-check.json`). 공유 논문에는 적용하지 않았다.

266그룹의 비용 집계는 `costs-audit.json`에 별도로 남겼다. 실행 시작부터 마지막
완료 시각까지 12,930.91초 중 job wall 합계는 10,968.51초, 시작 전 잠금·메모리
대기(`command.json`의 `wait_s`) 합계는 1,669.49초다. 나머지 292.91초는 slice 사이
양보와 관리 비용 등을 포함하는 시계상 차이이며 CPU 시간으로 해석하지 않는다.
`wait_s`만으로 잠금 대기와 메모리 대기를 각각 분해하지 않는다. 관측 가능한 CLI
checker 합계는 9,539.7초이고, RSS 제한 세 행에는 CLI 시간이 없다.
`reporting/audit_costs.py <새 스윕 디렉터리>`로 재현하며, 실행 중인 job은 이
완료-prefix 집계에서 제외한다. 별도 집계기의 wall·CLI·RSS 값과도 교차 대조했다.

보충식의 정렬 감사 범위를 subsort 경로까지 확장했다. 보충이 들어간 네 정규화
입력은 full signature의 519개 sort 중 사용하지 않는 78개를 제거하고 441개를
유지한다. 따라서 전체 선언 목록의 문자 단위 동일성을 주장하지 않는다. 695개
보충식의 typed variable, 관련 operator 선언 696개, 필요한 sort의 선언은 같으며,
유지된 모든 sort 사이의 subsort 도달 관계도 전체 기준과 같다. 실제 비교는
`completion-inputs-audit.json`의 `sort_order`에 있다. 중간 sort 제거로 경로가
끊어지는 최소 예에서도 감사가 차이를 탐지했다. `Sorted_certificate.create_slice`
와 base CRC snapshot은 모두 같은 `prune_signature=true` 경로를 사용한다.
이 검사는 signature pruning의 관측된 일관성 증거이며 정규화 규칙의 의미 보존
증명은 아니다.

2026-12-08 21:27:27 KST, job `0266` `$flatten_expressionList`가 base YES/YES로
완료됐다. 보충 전후 모두 620규칙이며 보충식은 0개다. MFE는 local confluence와
함께 두 정렬 의무를 남겼다: `cat($flatten-expressionList(...), cons(..., nil)) : List`
및 `cons(x:Val, cat(xs:List, ys:Text)) : Text`. wall 902.48초, CLI checker
900.1초, 표본 합산 RSS 최대 3,472,801,792 bytes이며 자식 프로세스 정리를
확인했다 (`crc-sort-obligations-0266.json`).

21:28 KST 재감사 기준 267/828그룹 중 CRC YES는 256개이며, 216개는 MFE가
sort-decreasing을 보고했고 40개에는 정렬 의무가 남았다. 완료 입력 288개의
보충식·operator·필요 sort·subsort 경로 감사가 통과했다. 누적 job wall은
11,870.99초, 시작 전 대기는 1,669.49초다. 전수 완료와 마지막 전체 감사는
아직 남아 있다.

2026-12-08 22:51:55 KST, job `0268` `$expression_as_lvalue`가 MAYBE로 완료됐다.
base 641규칙/보충식 0개는 sort-decreasing 보고와 조건부 임계쌍 6개를 남겼다.
첫 `SPEC636`은 같은 `$expression-as-lvalue(expression-base)` 호출이
`some(lvalue-base)`와 `some(#lvalue-base#)`에 각각 join할 때 두 결과의 joinability를
요구한다. 세 정규화는 모두 같은 646규칙/보충식 0개 입력이고 최종 출력도
바이트가 같다. 각각 임계쌍 `SPEC646` 한 개와 조건부 정렬 의무 12개가 남았다.
임계쌍의 두 결과는 `variant-sliceop-colon-0`과 `variant-sliceop-plus-colon-0`을
각각 포함한다. 이 미해결 의무를 원 시스템의 비합류성 반례로 해석하지 않는다.

전체 wall 4,179.79초, CLI checker 4,177.3초, 최대 표본 합산 RSS는
4,931,244,032 bytes다. 단계 사이 입력 저장 간격은 949.69초, 1,084.72초,
1,063.12초이며 순수 CRC 시간과 구분한다. 동일 입력의 세 재검사 비용도 frozen
정책대로 유지했다. slice 종료 후 CLI·네 wrapper·네 Maude가 모두 정리됐고
다음 slice가 시작됐다. `completed-case-0268.json`에 최종 행·비용·모든 단계의
입력/출력 해시·의무·정리 증거를 보존했다. 중간 전환 기록 세 파일도 보존했다.
모든 단계의 보충식이 0개이므로 이 결과나 비용을 새 695개 보충식의 효과로
해석하지 않는다.

정렬 의무 감사의 수량 집계를 보정했다 (2026-12-08 22:18 KST). MFE는
조건부 정렬 의무를 `cma`로 출력하는데 기존 parser가 `ma`만 세고 있었다.
의무 존재 marker로 판정하는 `OPEN_OBLIGATIONS` 분류는 처음부터 맞았다.
기존 완료 YES 중 `$exit_e`의 관측 의무 수를 0→1, `$find_type_e`를 1→3으로
정정했다. CRC 판정, 미해결 정렬 의무 41그룹이라는 집계, 원본 결과 TSV는
변하지 않았다. `sort-audit-cma-correction.json`에 영향 범위와 script hash를
남겼고, `ma`/`cma` 혼합·줄바꿈·잘린 출력 검사를 통과한 후 전체 완료 행을
재감사했다.

설치된 MFE 원본도 대조했다 (`mfe-message-format-check.json`).
`src/mfe.maude:823`의 메시지 생성은 confluence와 sort-decreasingness를 별도로
출력하며, `src/CRChC/crchc3u.maude:403`의 membership 출력기는 pending 의무를
`ma`/`cma` 두 형식으로 출력한다 (`All=false`). 실제 캡처 입력의 load 경로와
이 원본 경로가 같고, 시작 시 고정한 MFE 파일 11개 및 Maude 바이너리 해시도
모두 그대로다. 이는 출력 해석의 근거이며 부가 조건을 갖춘 합류성 증명을
새로 얻었다는 뜻은 아니다.

2026-12-09 00:03:32 KST에 첫 보충 base slice인 job `0273` `$empty_store`가
시작됐다. 실제 입력은 2→697규칙, 보충식 695개이며 guard를 쓰는 기존 규칙은
1개다. 실행 중인 입력을 00:05 KST에 별도 감사한 결과 typed 보충식과 관련
operator 선언 696개가 고정된 full confluence surface와 정확히 같았다.
사용하지 않는 78개 sort를 제거하고 441개 sort/1,105개 subsort edge를 유지하며,
필요 sort 선언과 유지된 sort 사이의 도달 관계도 full signature와 일치했다.
`first-supplemented-base-input-check.json`에 원본 해시와 비교 근거를 보존했다.
이 입력은 아직 checker 판정이 없고, 완료-prefix 감사와 구분한다.

첫 보충 base 입력의 module 도입은 입력 저장 후 357.33–392.34초 사이에
관측됐다 (2026-12-09 00:10 KST). 이 값은 캡처 입력 파일 시각과 35초 간격의
관찰로 구한 구간이며, 직접 계측한 parser 또는 CRC CPU 시간이 아니다. 상한
관측 시점에도 CRC 머리글/판정은 아직 없었다. 원시 관찰과 경계는
`module-introduction-window-0273.json`에 보존했다.

2026-12-09 00:33:36 KST, job `0273` `$empty_store`가 첫 정규화 재시도로
넘어갔다. base는 module 도입 뒤 CRC 머리글/의무를 출력하지 않았으며 입력
저장 시각 간격은 1,801.16초다. 1,800초 설정, 완료 marker 부재, 변경되지 않은
MFE bridge의 deadline/판정 분기를 대조해 시간 제한 전환으로 기록했다.
전체 CLI 최종 행은 아직 미완료이며 관측되지 않은 첫 의무를 추정하지 않는다.
첫 재시도는 698규칙/보충식 695개다. `normalized-retry-transition-0273.json`에
입력·출력 해시와 전환 근거를 보존했다. 이전 Maude는 RSS 0의 zombie로 slice
전체 종료 시 회수되며, 실제 계산은 새 재시도 하나다.

정규화 입력은 `CrcKeep < Val`과 `crck0`/`crcu0` 보조 선언을 추가한다.
기존 감사의 모든 sort가 원본 sort의 부분집합이어야 한다는 조건은 이 의도된
추가를 잘못 거부했다. `To_mfe`의 정규화 signature 복구와 대조한 뒤, 정규화
재시도에만 이 보조 sort를 허용하도록 독립 감사 코드를 수정했다. 실제 입력의
기존 sort 441개 사이 도달 관계와 695개 typed 보충식·관련 선언 696개는 같으며,
추가 보조 sort를 합친 선언은 442개다. 기존 sort 관계 변경, 임의 보조 sort,
기존 operator의 보조 sort 사용, 보조 operator의 미선언 sort 사용은 거부한다.
10개 회귀 검사와 완료 입력 297개 재감사 및 실제 재시도 입력 대조가 통과했다.
`completion-audit-crckeep-correction.json`에 변경 범위와 script hash를 남겼다.
측정 코드·입력·원본 결과 행은 바꾸지 않았다. 정규화의 전체 signature가 base와
동일하다고 주장하지 않으며, base CRC와 sorted certificate의 동일 계약 및
정규화 입력의 별도 검증 범위를 구분한다.

2026-12-09 01:03:36 KST, 첫 보충 base 그룹 `0273` `$empty_store`가 최종
TIMEOUT/TIMEOUT으로 완료됐다. 실제 캡처는 base 697규칙과 정규화 698규칙의
두 번이며, 각각 보충식 695개를 포함한다. 두 실행 모두 module 도입 뒤 CRC
머리글/의무를 출력하지 못했다. 전체 CLI 시간은 3,602.2초, 프로세스 wall은
3,604.48초, 최대 표본 합산 RSS는 1,584,873,472 bytes다. CLI·두 wrapper·두
Maude가 모두 정리되고 다음 slice로 진행했음을 확인했다. 규칙·정렬 일치
감사는 통과했으나 합류성 판정은 미증명이다. `completed-case-0273.json`에
최종 행, 두 입력의 계약·해시, 출력 해시, 비용과 정리 증거를 연결했다.
