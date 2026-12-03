# Interpreter 기록을 공통 안내로 사용한 성공 증인 실험

이 문서는 `43b31ecb`의 보존된 측정이다. 전제·반복 subtrace 안내 및 archive 비용의
후속 구현·실측은 [후속 보고서](INTERP_GUIDED_SUBTRACE.md)에 기록한다.

2026-12-03 KST. `new-rewrite`, 측정 구현 `43b31ecb18144340a3262005ab8fe91a55bc34dd`.
작업 트리는 `/root/spectec-core/.worktrees/rewrite-trs-run`이다.
[승인된 설계](INTERP_GUIDED_DESIGN.md)와 [구현 계획](INTERP_GUIDED_PLAN.md)에 따라
수집기, provenance, 두 구성기, 별도 프로세스 검증과 직렬 case study를 구현했다.

**작은 별도 명세에서는 같은 interpreter 성공 기록으로 만든 두 3단계 증인을
저장·검증하고 세 값 일치를 확인했다. P4의 두 성공 증인이라는 완료 기준은 충족하지
못했다.** 순수 Analysis의 `Program_ok`는 실행 보충식이 없는 `isStuckHead` 조건에서
미해결이다. raw는 empty/typedef/action에서 성공했고, 복잡한 세 입력은 시간 한도에
도달했다. 이 결과는 성공 도달 가능성과 미해결 의무에 관한 것이며 거부 증명이 아니다.

## 대상과 구현

sorted 대상은 `Rewrite.compile ~target:Analysis`의 규칙과 `To_mfe` 분석 정렬이다.
raw 대상은 같은 analysis slice의 `Termination.prepare(slice).input.rules` 그대로다.
두 구성기는 하나의 저장된 성공 기록을 읽으며, interpreter 값으로 target 중간항을
대체하지 않는다. native 규칙이나 추가 공리는 없다. 모든 중간항은 원 상태를 유지하고,
생성 이름과 map 순서 정규화는 디코딩된 최종 값 비교에서만 적용한다.

- `instrumentation/api/success_derivation`과 evaluator의 opt-in 관측은 source 선언·후보
  ordinal, 호출 입출력, 타입·함수 인자, 전제의 환경 snapshot, 반복 경로·원소, 실제
  cache entry의 성공 호출 참조, 상태 변화를 기록한다. 실패 후보의 자식과 바인딩 기록은
  rollback하지만, 그 안에서 성공해 cache에 남은 호출과 실제 gensym 효과는 보존한다.
  예외는 열린 frame을 닫은 뒤 원래 예외로 전달한다. 기존 tree 출력은 증명 기록으로 쓰지 않는다.
- `Provenance`는 source에서 특수화, `To_ctrs`, `Gensym`, `Reflect`, `Crc_surface`,
  slice/proof surface와 raw producer/consumer까지 sidecar DAG로 연결한다. 동일 본문의
  규칙도 occurrence로 구분하고, 관측 on/off의 순서 있는 규칙 출력이 같은지 검사한다.
  복합 reflection 조건에서 정확히 복원하지 못한 대응은 `unmapped-condition-origin`으로 남긴다.
- `Derivation_guide`는 성공 호출의 입력, 선택된 source 후보, 타입·함수 특수화를
  대상 규칙 후보의 우선순위로 사용한다. cache hit는 원 성공 호출을 따른다.
  **현재 구성기는 기록의 모든 전제·반복 recipe를 소비하는 직접 경로 복원기가 아니다.**
  수집된 상세 정보를 바탕으로 호출별 규칙 순서를 안내하고 나머지는 실제 규칙으로 탐색한다.
- `Raw_guided`는 directional producer/consumer 경로를 구성한다. consumer를 0단계와
  각 중간항에서 검사하며 중첩 위치를 올바르게 옮긴다. 성공 cache는 상태를 포함한
  정확한 시작항과 재생 가능한 경로를 보관한다. 값만 cache하거나 TIME_LIMIT을 불가능으로
  memoize하지 않는다. 산술·list·builtin도 동일 target 규칙으로 처리한다.
- `Sorted_certificate`는 정렬된 매칭과 각 조건의 두 forward 경로가 공통항에 도달하는
  join 증거를 저장한다. raw 조건의 방향성을 sorted join과 혼동하지 않는다.
  모르는 symbol/sort, 지원하지 않는 `owise` 등을 성공으로 허용하지 않는다.

## 저장과 독립 검증

`success_archive`의 JSON은 값·환경 DAG, 타입·함수 및 source 위치를 보존하고
독립 decoder로 구조와 참조를 검사한다. `Marshal` 역직렬화나 pretty-print 역파싱은
사용하지 않는다. 원 P4 전처리기가 만든 역방향 source span도 손실 없이 보존한다.
checksum은 파일 결속·손상 검사용이며 인증 서명이 아니다.

각 `export/`에는 `derivation.json`, `guide.json`, `provenance.jsonl`, `origins.json`,
`start.term`, `rules.tsv`, `proof.trs`, manifest와 단계별 시간·할당량이 있다.
`origins.json`은 full Analysis index, slice index, proof output ID와 raw group을 구분한다.
`budget-N/`에는 증인이 있을 때 `sorted.cert`/`raw.trace`, 각 replay 보고서와 최종 비교,
없을 때 전체 ground 항을 포함한 의무가 저장된다.

`replay-sorted`와 `replay-raw`는 새 프로세스에서 명세·입력을 다시 읽어 대상과 시작항을
재생성한다. archive의 spec/root input, 정확한 규칙·서명, 각 규칙 적용·조건·끝항을
재검사하고, 알려진 constructor만의 ground 정상형인지 확인한 뒤 디코딩한다.
`compare`도 기존 replay 보고서만 믿지 않고 증인을 다시 검사한다. 두 target 값이 있으면
동일 archive의 interpreter 출력까지 세 값을 비교한다. compiler·정렬 복구·인코더와
디코더는 공유 신뢰 기반이므로 이 검사는 compiler 의미 보존의 독립 정리가 아니다.

수집 실행을 재현하는 manifest는 설계보다 좁다. fresh state·cache·`check_determinism`
설정은 manifest의 명시적 필드 없이 고정 revision의 코드 기본값에 의존한다. include는
절대 경로를 기록하지만 header 집합의 내용 digest를 별도로 저장하지 않았다.
검증기는 다시 파싱한 입력과 archive root/시작항을 대조하므로 다른 입력의 증인을
허용하지 않지만, 원 수집 환경 전체를 manifest 하나로 복원하는 계약은 아직 미충족이다.

## 최종 case study

원자료는 [`_test/interp-guided-final-20261203-190027/`](../../../_test/interp-guided-final-20261203-190027/),
전체 행은 [results.tsv](../../../_test/interp-guided-final-20261203-190027/results.tsv),
요약·해시는 [assessment.json](../../../_test/interp-guided-final-20261203-190027/assessment.json)에 있다.
19:00:27–19:20:15 KST에 toy 1행과 P4 6입력 × 2/10/30초를 직렬 실행했다.
각 입력의 수집은 한 번이며 모든 예산과 두 target이 그 기록을 공유한다.
RSS 한도는 자식 프로세스당 16 GiB, 시작 전 요구 여유는 18 GiB였다.
기존 solver·Coq 작업은 중단하지 않았다.

| 입력 | 예산 | sorted | raw | raw 단계 | 독립 값 비교 |
|---|---|---|---|---:|---|
| 작은 별도 명세 `Pair(2)` | 2초 | MATCH_FOUND (3단계) | MATCH_FOUND | 3 | interpreter = sorted = raw |
| empty | 2/10/30초 각각 | UNRESOLVED | MATCH_FOUND | 25 | interpreter = raw |
| `typedef bit<8> Byte;` | 2/10/30초 각각 | UNRESOLVED | MATCH_FOUND | 108 | interpreter = raw |
| `action a() { ; }` | 2/10/30초 각각 | UNRESOLVED | MATCH_FOUND | 163 | interpreter = raw |
| basic_routing-bmv2.p4 | 2/10/30초 각각 | UNRESOLVED | TIME_LIMIT | — | target 값 없음 |
| parser-unroll-test3.p4 | 2/10/30초 각각 | UNRESOLVED | TIME_LIMIT | — | target 값 없음 |
| init-entries-bmv2.p4 | 2/10/30초 각각 | UNRESOLVED | TIME_LIMIT | — | target 값 없음 |

최종 측정의 실행 오류·프로세스 시간 한도·RSS 한도 종료는 없었다. 다른 constructor
값도 관측하지 않았다. 이는 다른 값의 부재나 탐색의 완전성을 증명하지 않는다.
toy의 성공은 P4의 완료 기준으로 계산하지 않는다.

다음 비용은 **30초 예산 행**이며 단위는 초다. `기록/안내`(`serialize_guide_s`)는
archive 직렬화·decode/check, guide 생성 및 그 사이 GC를 포함한다. 최종 파일 쓰기와
guide JSON 인코딩은 이 열 밖이며 export·전체 wall에 포함된다.
replay는 재생성 setup과 decode를 제외한 검증부 시간이다.
전체 wall과 RSS에는 해당 행의 공통 export, 구성, 수행한 별도 replay·비교 프로세스가
모두 포함된다. sorted 증인이 없어 P4 sorted replay는 실행하지 않았다.

| 입력 | 수집 | 기록/안내 | sorted 구성 | raw 구성 | raw replay | 전체 wall | 최대 RSS GiB |
|---|---:|---:|---:|---:|---:|---:|---:|
| empty | 0.694 | 1.250 | 0.0013 | 0.00235 | 0.323 | 44.171 | 5.142 |
| typedef | 0.540 | 1.335 | 0.0018 | 0.00253 | 0.221 | 37.779 | 5.143 |
| action | 0.630 | 1.472 | 0.0012 | 0.00456 | 0.231 | 34.555 | 5.143 |
| routing | 1.295 | 115.220 | 0.786 | 30.011 | — | 206.668 | 10.595 |
| parser | 0.990 | 58.416 | 0.630 | 30.007 | — | 132.194 | 7.625 |
| entries | 1.121 | 140.128 | 0.875 | 30.021 | — | 225.484 | 10.255 |

소형 세 입력의 같은 행에서 최초 raw 후보는 각각 0.00235/0.00253/0.00456초,
export부터 독립 검증 완료까지는 36.903/32.176/28.960초였다. 별도 raw replay 프로세스
wall은 5.811/5.521/5.524초이며, 그 안의 setup은 5.353/5.195/5.176초,
decode는 0.109/0.081/0.081초였다. 값 비교 자체는 약 8–13마이크로초지만
`compare`의 재생성·재검증 비용은 전체 wall에 포함한다.

| 입력 (30초 행) | 기록 node | 폐기 node | raw 방문 | 후보 시도 | 전이 | cache hit | 안내 사용 |
|---|---:|---:|---:|---:|---:|---:|---:|
| empty | 104 | 0 | 50 | 52 | 101 | 10 | 42 |
| typedef | 522 | 197 | 430 | 378 | 841 | 36 | 66 |
| action | 767 | 46 | 832 | 265 | 1125 | 38 | 98 |
| routing | 422,284 | 188,080 | 657 | 2,487 | 3,142 | 10 | 738 |
| parser | 272,391 | 101,675 | 876 | 3,352 | 4,226 | 10 | 962 |
| entries | 391,432 | 167,418 | 662 | 2,507 | 3,167 | 10 | 743 |

`raw_visited`는 이 구성기가 방문한 서로 다른 국소항 수이며 옛 전체 상태 BFS의 방문
수와 다르다. `raw_attempts`는 root 후보 검사 횟수다. `raw_transitions`는 `apply` 호출
(실패한 매칭 포함)과 경로를 따라 중간항을 다시 검사하는 replay step의 합이다.
따라서 이 계수를 성공 규칙 적용 수나 최종 증인의 길이로 해석하지 않는다.
`*_first_witness_s`는 target 구성기 내부 최초 후보 시간이며 `*_first_verified_s`는
그 행의 export·구성·선행 replay까지 합산한 검증 완료 시각이다. 전체 driver는 입력당
export를 한 번 수행하지만 각 행의 `total_wall_s`에는 공통 export를 다시 귀속하므로
행을 합하면 실제 driver wall과 같지 않다. routing 국소 실험은 이 행별 시간에서 제외한다.
각 명령의 argv·작업 위치·wall/RSS·자원 한도는 `command.json`/`process.json`에 있다.

## routing의 기존 Decls_ok 의무

기존 `final-v1/routing/budget-30/obligations.json`의 ground helper를 새 구성기에
그대로 주었다. 옛 bundle의 전체 규칙과 시작항, consumer 20142의 lhs/rhs가 현재
target과 같은지 먼저 검사했다. 같은 엔진·입력·10초 한도에서 안내 on/off만 바꿨다.

| 안내 | 결과 | 탐색 초 | 방문 | 후보 시도 | 전이 | cache hit | 안내 사용 | 프로세스 wall 초 |
|---|---|---:|---:|---:|---:|---:|---:|---:|
| off | TIME_LIMIT | 10.000 | 669 | 1,273 | 1,941 | 10 | 0 | 53.647 |
| on | TIME_LIMIT | 10.010 | 296 | 1,067 | 1,362 | 10 | 379 | 53.930 |

원자료: [off](../../../_test/interp-guided-final-20261203-190027/routing/local-off/local.json),
[on](../../../_test/interp-guided-final-20261203-190027/routing/local-on/local.json).
두 실행 모두 성공 지점에 도달하지 않아 **탐색 감소나 가속을 입증하지 못했다**.
시간 한도 안의 더 적은 방문 수는 처리량·경로·안내 비용의 영향을 함께 받는다.
옛 sorted-guided/BFS와의 속도비나 trace 없는 interpreter baseline 0.357초와의
속도비는 계산하지 않는다. 동시 solver 부하도 남아 있다.

## 미해결 의무와 재현성

P4 sorted의 첫 의무는 모두 Analysis rule 20288, condition 0, source call 0이다.

```text
isStuckHead($empty_typingContext) = false
```

source는 `5-typing/5.11-typing-declaration.spectec:1157`의 `Program_ok`다.
순수 Analysis에는 `isStuckHead`를 제거하는 규칙이 없어 이 guard가 닫히지 않는다.
`Termination.proof_surface`는 이 guard를 producer→binder 조건으로 복구하므로
raw는 별도로 진행한다. 두 표면의 condition 번호가 같아도 조건항은 다르다.
원 TRS나 sorted 표면을 바꾸지 않고 `sorted-obligations.json`에 남겼다.

복잡 입력 세 개의 raw 30초 파일은 모두 root group producer 20139, consumer
20140/20141/20142의 세 열린 frame을 담는다. 안쪽 frame은 condition 2의 다음 의무다.

```text
helper:  u_7565(Decls_ok($empty_typingContext, $flatten_p4program(P), St0), carried...)
pattern: tuple(tuple(?TC_1, ?declarationIR), ?St1)
```

여기서 `P`, `St0`, `carried...`는 문서에서만 축약했다. 실제
[routing](../../../_test/interp-guided-final-20261203-190027/routing/budget-30/raw-obligations.json),
[parser](../../../_test/interp-guided-final-20261203-190027/parser/budget-30/raw-obligations.json),
[entries](../../../_test/interp-guided-final-20261203-190027/entries/budget-30/raw-obligations.json)
파일에는 ground subject·helper·consumer pattern과 source call ID, Analysis rule·조건
번호가 모두 있다. `producer` 필드는 group 시작 20139이며, condition 2 직전 단계는
raw rule 20141이다. source call 0 및 `origins.json`→`provenance.jsonl`의 부모를 따라
원 source와 변환 이력을 확인할 수 있다.

이 의무는 조건 진입점의 재실행 자료다. 한도 직전의 전체 frontier나 모든 부분 경로를
저장한 재개 checkpoint는 아니다. 첫 두 frame은 뒤 조건을 기다리는 바깥 frame이며,
어떤 frame도 실패·불가능 증명으로 해석하지 않는다. unmapped 호출은 routing/parser/
entries 각각 4,274/3,050/3,328건으로 기록했으며 임의 대응이나 규칙을 넣지 않았다.

## 검증과 비용상 한계

관련 rewrite 및 interpreter relation/context 회귀 검사는 종료 코드 0이었다.
실제 실패 후보에서의 cache 생성·재사용, 바인딩 rollback, 익명/shared-AST 후보,
중첩·빈 반복, 예외, 타입·함수 인자, gensym 및 관측 off 동작을 검사한다.
구성기 검사는 중첩 조건 위치, zero/intermediate consumer, raw 방향성과 sorted join의
차이, 조건 실패 rollback, 경로 cache 및 한도 뒤 재시도를 포함한다.
sorted의 sort/subsort·조건·위치와 archive 참조 변조도 별도 단위 검사 대상이다.

저장 파일 [감사 결과](../../../_test/interp-guided-final-20261203-190027/audit/assessment.json)는
**10/10 통과**다. 정상 공통 기록의 두 증인과 세 값 비교 1건, raw 규칙 밖 단계·잘못된
시작항·생략 단계·위조 replay 보고서, checksum을 다시 맞춘 다른 spec·규칙 목록,
sorted 규칙 밖 단계·다른 guide·추가 조건 주입 9건을 별도 프로세스로 검사했다.

복잡 입력의 archive는 약 421–680 MB, 입력마다 저장한 provenance JSONL은 약
545 MB다. 완전한 기록 저장과 재검사는 여전히 비싸다. 앞선 4/8 GiB 진단 실행에서
관측된 RSS_LIMIT/오류는 별도 디렉터리에 보존했고 최종 19행에 섞지 않았다.
checksum streaming, type-aware 공유 value encoder, 직접 term codec, phase 사이 GC를
적용했지만 최종 peak RSS는 7.625–10.595 GiB이고 raw 성공을 늘리지 못했다.

후속 개선 지점은 전제·반복 recipe를 더 직접 소비하는 안내, 복합 reflection origin의
명시적 대응, 큰 기록의 저장·재검사 비용과 수집 환경 manifest의 완전성이다.
현재 실험으로 이 개선의 효과를 주장하지 않는다.

## 실행 명령과 이력

작업 트리 루트에서 새 디렉터리로 실행한다. 기존 결과를 덮어쓰거나 일부 행을 섞지 않는다.

```sh
TZ=Asia/Seoul opam exec --switch=spectecx -- dune build --root . -j 1 spectec/test/rewrite/interp_guided_experiment.exe
TZ=Asia/Seoul python3 spectec/test/rewrite/run_interp_guided.py --out _test/interp-guided-fresh --rss-limit-gib 16
TZ=Asia/Seoul python3 spectec/test/rewrite/test_interp_guided_driver.py _build/default/spectec/test/rewrite/interp_guided_experiment.exe _test/interp-guided-audit-fresh
TZ=Asia/Seoul opam exec --switch=spectecx -- dune runtest --root . -j 1 spectec/test/rewrite spectec/test/interp/relation spectec/test/interp/context
```

기존 export에서 복잡 입력의 의무를 다시 구성하려면 fresh result 경로를 준다.
다음 예는 routing이며 parser/entries도 같은 명령 형식이다.

```sh
TZ=Asia/Seoul _build/default/spectec/test/rewrite/interp_guided_experiment.exe construct _test/interp-guided-final-20261203-190027/routing/export _test/routing-reconstruct-fresh 30 on
```

저장된 raw 증인의 새 검증 디렉터리는 trace만 복사해 만든다. sorted는 `sorted.cert`를
복사하고 `replay-sorted`를 사용한다. 기존 replay 보고서를 덮어쓰지 않는다.

```sh
mkdir _test/typedef-replay-fresh
cp _test/interp-guided-final-20261203-190027/typedef/budget-30/raw.trace _test/typedef-replay-fresh/
TZ=Asia/Seoul _build/default/spectec/test/rewrite/interp_guided_experiment.exe replay-raw _test/interp-guided-final-20261203-190027/typedef/export _test/typedef-replay-fresh
```

기존 sorted-guided 전용 드라이버·파서·테스트 8개는 `849b32f2`에서 교체했다.
재사용하는 `Trs_run`, `Trs_trace`, `Unravel` 및 일반 `To_mfe.rule_labels` API는 유지한다.
원 구현·실측·audit는 `68959259`와 `_test/trs-guided-20261203-1203/`에 남아 있다.
[옛 보고서](TRS_GUIDED.md)의 sorted는 실행 보충식이 있는 다른 표면이며 이번 결과와
같은 컬럼으로 합치지 않는다. 메인 논문·sweep·기존 termination/Coq 작업은 변경하지 않았다.
