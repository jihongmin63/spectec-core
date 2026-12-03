# Sorted 실행으로 안내한 raw TRS 성공 증인

> 이 문서는 `68959259`에 보존한 sorted-guided 구현의 과거 실측이다.
> 해당 전용 구현은 `849b32f2`에서 interpreter 공통 기록 방식으로 교체했다.
> 새 결과는 [INTERP_GUIDED.md](INTERP_GUIDED.md)에 별도로 기록한다.
> 이 문서의 sorted는 실행 보충식이 있는 `run --structural` 표면이며,
> 새 실험의 순수 Analysis CTRS와 다르다. 아래 수치·원자료는 그대로 보존한다.

2026-12-03 KST. 측정 당시 브랜치는 `new-rewrite`, HEAD는
`22d2822841d358a167c0c2236823abbb1de85867`이며, 그 위 작업 트리의 구현을 측정했다.
검증 대상은 analysis slice의 `Termination.prepare.input.rules` 그대로다.
sorted 실행은 목표값과 탐색 순서의 힌트를 제공하며, 저장하는 모든 단계는
그 raw 규칙의 방향성 있는 매칭·치환으로 구성한다.

작업 위치는 `/root/spectec-core/.worktrees/rewrite-trs-run`이다.
원자료 루트는 `_test/trs-guided-20261203-1203/`, 최종 측정은 그 아래
`final-v1/`이다. 기존 `_test/trs-run/` 증인이나 메인 worktree의
`_test/trs-cost-20261203-1015/` 비용 측정을 덮어쓰지 않았다.

## 최종 실측

2026-12-03 12:31:47–12:39:10 KST, driver wall 442.97초.
empty → typedef → action → routing → parser-unroll → table-entries 순으로
각각 2/10/30초를 측정했다. 18행 중 작은 세 입력의 9행은 MATCH_FOUND,
복잡한 세 입력의 9행은 TIME_LIMIT이다. 여섯 입력 모두 interpreter와 sorted의
canonicalized 값이 일치했다. DIFFERENT_FOUND와 최종 측정의 실행 오류는 0이다.

아래는 **30초 예산 행 전체**다. 작은 입력은 첫 증인을 찾으면 즉시 멈췄으며,
그 행의 search 시간이 최초 증인 발견 시간이다. 방문 수는 국소 항 기준이다.

| 입력 | 결과 | search 초 | trace 단계 | 방문 수 | 최대 RSS MiB |
|---|---|---:|---:|---:|---:|
| empty | MATCH_FOUND | 0.000875 | 25 | 50 | 386.8 |
| typedef | MATCH_FOUND | 0.013315 | 126 | 476 | 374.6 |
| action | MATCH_FOUND | 0.015299 | 185 | 881 | 370.1 |
| basic_routing-bmv2.p4 | TIME_LIMIT | 30.279281 | — | 1,995 | 534.9 |
| parser-unroll-test3.p4 | TIME_LIMIT | 30.346538 | — | 2,092 | 556.5 |
| init-entries-bmv2.p4 | TIME_LIMIT | 30.321291 | — | 1,930 | 509.8 |

| 입력 | sorted 초 | 추출 프로세스 wall 초 | 별도 replay 초 | 값 검증 초 | 전체 wall 초 |
|---|---:|---:|---:|---:|---:|
| empty | 0.729 | 1.575 | 4.306 | 6.142 | 23.947 |
| typedef | 0.730 | 1.566 | 4.186 | 6.216 | 24.164 |
| action | 0.740 | 1.459 | 4.095 | 6.248 | 23.924 |
| basic_routing-bmv2.p4 | 118.730 | 32.542 | 미수행 | 미수행 | 163.066 |
| parser-unroll-test3.p4 | 0.726 | 32.381 | 미수행 | 미수행 | 44.415 |
| init-entries-bmv2.p4 | 0.830 | 32.763 | 미수행 | 미수행 | 45.057 |

전체 wall에는 표의 단계 외에 interpreter/export 및 독립 sorted-check도 포함한다.
마지막 세 행의 미수행은 raw 증인이 없어 replay/3자 비교를 실행하지 않았다는 뜻이다.
sorted/interpreter 비교 자체는 여섯 입력 모두 수행했다. 30초 행에서 앞 단계까지
포함한 첫 증인 시각은 empty 12.557초, typedef 12.848초, action 12.730초다.
2·10·30초의 모든 원 수치와 단계별 비용은
[`results.tsv`](../../../_test/trs-guided-20261203-1203/final-v1/results.tsv)에 있다.

비어 있지 않은 실제 증인:

- [`typedef trace`](../../../_test/trs-guided-20261203-1203/final-v1/typedef/budget-2/witness.trace):
  입력 `typedef bit<8> Byte;`, 최종 디코딩 값 `[ typedef bit < 8 > Byte ; ] ;`,
  126단계. 최초 발견 0.011011초, 별도 replay 및 3자 값 비교 통과.
- [`action trace`](../../../_test/trs-guided-20261203-1203/final-v1/action/budget-2/witness.trace):
  입력 `action a() { ; }`, 최종 디코딩 값 `[ action a ( [] ) { [ ; ] } ] ;`,
  185단계. 최초 발견 0.015752초, 별도 replay 및 3자 값 비교 통과.

최초 발견 시간은 기존 baseline에서 계측하지 않은 항목이다. 같은 복잡한 세 입력의
baseline 30초 행은 모두 TIME_LIMIT이며 전체 wall/RSS는 routing 33.976초/345.797MiB,
parser-unroll 33.979초/343.895MiB, table-entries 34.206초/345.422MiB였다.
이번 결과는 이 세 입력에서 증인을 얻거나 전체 비용을 줄이지 못했다.
baseline의 방문 수 17,585/20,579/16,655는 전체 상태 BFS 기준이어서 위 방문 수와
직접 비교하지 않는다. 서로 다른 실행기·RSS 계측·동시 부하의 측정이다.

## 복잡한 입력의 미해결 의무

세 입력 모두 30초 한도에서 가장 안쪽의 활성 조건은 analysis rule `sg-20288`
(`Program_ok`)의 condition 2다. raw chain은 producer 20139에서 시작하며,
이 조건으로 들어가는 producer는 20141, consumer는 20142다.

```text
subject: Decls_ok($empty_typingContext, $flatten_p4program(P), St0)
pattern: tuple(tuple(?TC_1, ?declarationIR), ?St1)
```

여기서 `P`와 `St0`는 설명용 축약이다. 실제 파일에는 입력에서 인코딩한 ground
P4 항과 고정된 gensym seed가 완전히 들어 있다. subject 문자열 길이는 routing
307,503자, parser-unroll 238,214자, table-entries 336,807자다.
각각의 [`routing`](../../../_test/trs-guided-20261203-1203/final-v1/routing/budget-30/obligations.json),
[`parser-unroll`](../../../_test/trs-guided-20261203-1203/final-v1/parser-unroll/budget-30/obligations.json),
[`table-entries`](../../../_test/trs-guided-20261203-1203/final-v1/table-entries/budget-30/obligations.json)
파일의 마지막 `obligations` 원소에 raw helper·subject·consumer rule을 보관했다.
이것은 조건 탐색이 시작된 ground 의무이며, 한도 직전의 모든 중간 상태를 저장한
checkpoint는 아니다. 앞선 두 frame은 이미 후보를 내고 후속 조건을 기다리는
바깥 frame이다.

현재 드라이버는 이 `Decls_ok` 의무의 성공 경로를 예산 내에 못 찾았다.
특정 Boolean mirror/eqg/stuck 보충식 때문에 방향성 경로가 없다는 증인은
발견하지 않았다. 최초의 미해결 의무를 분리해 재현할 수 있지만, 이를 최초의
의미론적 불일치라고 판정하지 않는다.

## 검증 계약

`trs_guided_experiment.exe export*`는 동일 P4와 spec으로 interpreter 결과,
analysis 시스템, raw 시작항, exact proof TRS를 만든다. 규칙은 `rules.tsv`와
손실 없는 `rules.json`에 함께 보관한다. 후자는 변수 이름에 괄호·공백이 있는
경우에도 진단용 문자열을 다시 파싱하지 않기 위한 표현이다. 기존 trace digest는
`rules.tsv`로 계산하며 형식은 변경하지 않았다.

`Unravel.unconditional_rules`의 provenance에는 원 source rule, 연속된 TRS
규칙 구간, 의존 순서로 재배치한 원래 condition index를 추가했다.
`To_mfe.module_of_system ~rule_labels:true`는 analysis 규칙에만 `sg-N`
label을 붙인다. 기본값은 false다. Boolean mirror, `eqg false [owise]`,
`isStuckHead` 보충식에는 source 번호를 부여하지 않는다.

`conditions.tsv`는 analysis 조건과 `Termination.proof_surface` 조건 양쪽을
보존한다. 따라서 `isStuckHead` guard를 premise binder로 복구한 차이를 숨기지
않고 producer/consumer 번호에 연결한다. 규칙 번호와 condition index는 모두
0부터 시작한다. 현재 P4 bundle의 raw 규칙은 38,746개이며 저장된 과거
`rules.tsv`와 바이트 단위로 같다. digest는
`7f1b6647aee0509f7be060ba71edf215`다.

추출된 trace마다 기존 CLI `run --trs --replay-trace`를 별도 프로세스에서
실행한다. 그 뒤 `trs_guided_experiment.exe verify`가 다음을 확인한다.

1. 현재 spec·P4에서 재인코딩한 시작항과 trace 시작항의 구조적 동일성.
2. 다시 준비한 정확한 rules/proof/provenance와 저장된 bundle의 동일성.
3. 규칙 digest, 모든 위치·규칙 매칭, 끝항을 검사하는 `Trs_trace.replay`.
4. defined symbol 부재 및 적용 가능한 raw 규칙 부재인 constructor 정상형.
5. IL 값으로의 디코딩과 interpreter·sorted 결과와의 canonicalized 값 일치.

sorted 결과는 `sorted-result.txt`만 믿지 않는다. 저장된 `sorted.maude`가 현재
compiler의 모듈·시작항·허용된 trace 명령과 일치하고, `sorted.log`가 `Bye.`로
끝나며 단 하나의 완전한 result를 갖는지 확인한다. 그 result와 별도 결과 파일을
대조하고 로그에서 읽은 값을 디코딩한다. `check-sorted`는 TRS 증인을 못 찾은
입력에서도 이 검증과 interpreter 비교를 수행한다. 실행 산출물의 출처는
명령·stdout/stderr·바이너리/입력/spec SHA256 및 최종 artifact SHA256으로 고정한다.

## 경로 구성과 되돌리기

`trs_sorted_trace.py`는 Maude trial tree를 읽는다. 조건 실패·재시도 시 해당
조건과 그 뒤 조건의 하위 event 및 substitution을 모두 버리고, 부모 trial이
성공한 경우에만 자식 event를 commit한다. 같은 문자열의 조건이 여러 번
나타나도 condition 위치로 되돌린다. 잘렸거나 모순된 protocol은 diagnostics를
내며 추출기가 거부한다. 문자열 event 자체를 TRS 단계로 바꾸지는 않는다.

`trs_guided.py`는 성공 event의 ground redex와 source label을 규칙 후보 순서에만
사용한다. 바인딩은 매번 raw lhs를 현재 raw 항에 매칭해서 새로 구한다.
조건 규칙은 `l → u1(s1, carried) →* u1(t1, carried) → u2(...) →* r`로
탐색한다. consumer를 0단계와 매 중간항에서 검사하므로 `len(...)` 같은
defined-symbol 패턴을 정상화 전에 소비할 수 있다. 조건의 두 항이 같은 정상형을
갖는다는 이유로 역방향 단계를 만들지 않는다.

중첩 조건의 내부 위치 `q`는 바깥 위치 `p`에서 `p@[0]@q`로 들어 올린다.
실패한 후속 조건에서는 앞 조건의 다른 경로로 backtrack하며 이전 바인딩과
부분 trace를 재사용하지 않는다. carried 인자는 고정한다. 재귀 cycle guard와
목표 지향 DFS를 쓰는 불완전한 전략이다. 성공/실패 memo는 구현하지 않았고,
TIME_LIMIT을 불가능으로 캐시하지 않는다. raw 항의 구조적 동등성만 사용하며,
생성 이름·map 순서 canonicalization은 최종 값 비교에만 적용한다.

목표와 raw 모양이 다른 constructor 정상형을 만나면 그것도 별도 trace로 저장하고
replay·decode·canonical 비교한다. 같은 값이면 MATCH_FOUND, 다른 값이면
DIFFERENT_FOUND로 분리한다. decode/검증 오류는 VALIDATION_ERROR다.

## Trace 수집 범위

작은 입력에서 condition/whole/substitution을 모두 켠 trace와 실제
`spectecx run --structural --p4 ... --check-p4` 호출을 확인했다.
`structural-cli-launcher/stdout`의 결과는 MATCH이며,
`structural-cli/{original.maude,traced.maude,sorted.log}`에 wrapper가 받은
원 입력과 trace를 보관했다. 작은 입력의 전체 trace pilot은
`pilot-v2/`, body/whole/substitution을 끈 pilot은 `compact-pilot-v1/`이다.

복잡한 세 입력은 full trace와 compact 전체 trace 모두 각각 출력 1GiB 상한에
도달했다(`complex-pilot-v1/`, `compact-pilot-v1/`). 이는 OUTPUT_LIMIT이며
TRS 경로 부재나 입력 거부가 아니다. 최종 측정은 여섯 입력 모두 동일하게
`trace select Program-ok`를 사용했다. 관측되는 최상위 성공 rule은 힌트로
사용하고, 생략된 내부 경로는 raw 국소 탐색으로 확보한다. 따라서 최종 결과를
모든 sorted 내부 단계를 자동 변환한 결과로 해석하지 않는다.

완전 trace에서 대응 label이 없는 보충 event는 `sorted_supplemental_events`로
남긴다. root 선택으로 보이지 않은 event에는 이 목록이 완전하지 않다.
어느 경우에도 보충식을 raw 규칙에 추가하지 않는다.

## 예산과 계측

검색 예산은 2/10/30초, 상태 상한은 1,000,000이다. 예산만 바꾸고 bundle과 전략은
같게 유지한다. sorted 실행은 별도 300초 wall 한도다. export·sorted·sorted-check는
입력당 한 번 수행하고 각 budget 행의 전체 wall에는 이 비용을 전부 포함한다.
`completion.json`에는 실제 driver wall도 별도로 남긴다.

`results.tsv`/`results.json`은 export, sorted, sorted-check, extraction 프로세스
wall, 순수 search, 별도 CLI replay, 값 검증, 전체 wall을 분리한다.
`first_match_seconds`는 탐색 시작부터 최초 canonical 일치 증인의 발견까지이며,
`first_match_pipeline_seconds`는 그 앞 export·sorted·sorted-check·추출 setup을
포함한다. 증인의 유효성은 뒤의 별도 replay/verify가 확정한다.

`visited`는 재귀적 국소 문제와 중간 chain에서 만난 고유 raw 항 수다. 기존 BFS의
전체 시작항 기준 상태 수와 단위가 다르다. `transitions`에는 중첩 subtrace를
다시 올려 검사한 횟수도 포함한다. 이 수치로 두 탐색기의 처리량 비율을 주장하지
않는다. 시간 한도는 협력적이므로 큰 항의 매칭·치환·진단 문자열 생성 중 소폭
초과할 수 있다.

RSS는 0.1초 간격의 소유 process group RSS 합계 최대값이다. 공유 페이지가 중복
계산될 수 있고 샘플 사이 순간 peak를 놓칠 수 있다. 기존 baseline의 `/usr/bin/time`
peak RSS와 계측 방식도 같지 않다. 프로세스당 RSS 4GiB·stdout 1GiB 한도를 두고
모든 무거운 실행을 직렬로 했다. 시작 전 memory working estimate 여유 6GiB를
확인하며 기존 termination·Coq 프로세스는 중단하지 않았다.

## 검증 항목

`dune build --root . -j 1 --force @spectec/test/rewrite/runtest`를 통과했다.
기존 rewrite/solver/pipeline/AL/TRS/CLI 검증에 더해 provenance 규칙 순서,
JSON 변수명 roundtrip, Maude 로그 결속 fixture를 확인했다. Python은 새 28개와
기존 corpus 5개 테스트를 통과했다. 주요 회귀 검사는 중첩 위치 올리기,
실패 후 바인딩·하위 trace rollback, 같은 문자열 조건의 재시도,
0단계·중간 defined-symbol 패턴 소비, joinability와 방향성의 구분,
규칙 밖 힌트의 무권한성, TIME_LIMIT 후 재시도다.

실제 저장 파일을 이용한 직렬 audit은 8/8 통과했다
([`audit-v1/results.json`](../../../_test/trs-guided-20261203-1203/audit-v1/results.json)).
과거 empty 6단계 증인은 독립 replay 및 현재 입력·sorted·interpreter 값 검증을
각각 통과했다. 변조 파일은 아래 원인으로 거부됐다.

| 변조 | 실제 검증 메시지 |
|---|---|
| digest | `trace rules digest differs` |
| 규칙 목록 밖 번호 | `trace rule index out of range` |
| 존재하지 않는 위치 | `trace position out of range` |
| 끝항 | `trace final term differs` |
| empty 증인을 typedef 입력에 연결 | `trace start differs from re-encoded input` |
| sorted 결과 파일만 변경 | `saved sorted result differs from sorted log result` |

코드 독립 리뷰에서 지적한 raw 모양이 다른 값의 별도 비교, 실행 실패 행의 시간/RSS,
sorted 로그와 결과 파일의 연결을 반영했다. 원 TRS 규칙 변경이나 추가 공리는 없다.
메인 worktree의 논문·sweep 변경은 건드리지 않았다. 사용자 후속 지시에 따라
이 구현과 보고서를 커밋으로 보존하고, 새 접근은 같은 브랜치의 후속 커밋으로 쌓는다.

## 재현 명령

worktree 루트에서 실행한다. 출력 디렉터리는 반드시 새 경로여야 한다.

```sh
TZ=Asia/Seoul opam exec --switch=spectecx -- \
  dune build --root . -j 1 spectec/test/rewrite/trs_guided_experiment.exe \
  spectec/bin/main.exe @spectec/test/rewrite/runtest

TZ=Asia/Seoul PYTHONDONTWRITEBYTECODE=1 \
  python3 spectec/test/rewrite/run_trs_guided.py \
  --out _test/trs-guided-new --root-trace \
  --cases empty typedef action routing parser-unroll table-entries \
  --budgets 2 10 30
```

고정된 bundle에서 조건 탐색만 재현하려면:

```sh
TZ=Asia/Seoul PYTHONDONTWRITEBYTECODE=1 \
  python3 spectec/test/rewrite/extract_trs_guided.py \
  _test/trs-guided-20261203-1203/final-v1/routing/bundle \
  _test/trs-guided-routing-new --compact --budget 30 --max-states 1000000
```

개별 export/sorted/check-sorted/replay/verify의 정확한 argv는 각각의
`command.json`에 있다. `manifest.json`은 binary·spec·P4·include·실험 Python의
SHA256과 HEAD를, `source/`와 `source.patch`는 실험 당시 소스를 보관한다.
`completion.json`은 생성된 일반 파일의 SHA256 목록이다.

## 주장 범위

MATCH_FOUND는 해당 입력의 해당 값으로 가는 정확한 raw TRS 경로가 있다는
성공 증인이다. sorted-guided 경로를 독립적인 unsorted 평가 전략의 성공이나
모든 결과의 동치로 표현하지 않는다. 첫 성공에서 탐색을 멈추므로 다른 값 부재도
보장하지 않는다. TIME_LIMIT, STATE_LIMIT, UNRESOLVED, 실행 오류는 거부가 아니며
거부 증명은 별도 과제다.
