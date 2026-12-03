# 성공 subtrace의 조건·위치 안내와 archive 비용

2026-12-03–04 KST. `new-rewrite`, 구성기 구현 `925c03d7` + `cc5b8da3`, archive 구현
`1ea03aa2`, 자원 대기 드라이버 `e78fb993`.
상태 cache 회귀는 `f5b9cd11`에 추가했다.
이 작업은 [이전 실험](INTERP_GUIDED.md)의 후속이다. 순수 Analysis sorted와
`Termination.prepare(analysis slice).input.rules`의 순서 있는 raw 규칙 목록은
변경하지 않았다. 성공 도달 가능성을 검사하며 거부·유일성 증명은 시도하지 않는다.

직접 subtrace 안내의 사용은 회귀와 실측에서 확인했다. 최종 19행에서 P4 raw는
empty/typedef/action의 9행을 독립 검증했고, 복잡 세 입력의 9행은 TIME_LIMIT이다.
P4 sorted의 기존 장벽은 남았으므로 P4 두 증인을 달성하지 못했다.
공유 입력 digest는 guide 생성 시간을 줄였고, streaming IO는 단독 비교에서 RSS를
낮췄지만 wall을 늘렸다. 복잡 P4의 증인 성공률이나 구성 속도가 개선됐다는 증거는 없다.

## 직접 사용하는 정보와 검증 경계

`Derivation_guide`는 이제 성공한 호출만의 전역 후보 표 외에 committed subtrace를
저장한다. 전제의 source path, 반복 그룹과 각 원소의 node/index, 선택된 익명 후보의
ordinal, 현재 호출의 상태 구간과 실제 cache origin을 보존한다. 실패 후보의 자식은
그 후보의 성공 경로에 포함하지 않는다. 뒤의 cache hit가 참조한 성공 호출은 원래
archive에서 따라간다. 타입/함수 인자는 기존 특수화 선택과 계속 결속한다.

`Condition_routes`는 To_ctrs의 source-condition, Gensym hoist, Reflect의
condition-map/edit/insert, Crc_surface의 fold/drop/order/rebind recipe를 읽어
source 전제 경로를 raw producer/consumer에 연결한다. `Unravel.condition_order`
때문에 source 조건 번호와 raw 순번을 혼동하지 않는다. 복합 reflection에서 출처를
확정하지 못한 조건은 `missing=true`로 저장하고 enclosing subtrace로 돌아간다.
아직 모든 생성 helper와 source 전제의 정확한 대응을 복원하는 구현은 아니다.

raw 구성기는 해당 전제의 성공 자식 호출을 찾아 현재 target 항의 실제 중첩 위치를
안내받는다. 기록된 반복·호출 순서로 그 위치의 producer와 후속 조건 경로를 먼저
시도한다. 무조건 규칙의 RHS로 이동할 때도 호출 문맥을 이어간다. 중첩 위치에서 적용된 producer는
그 위치의 source call을 다음 문맥으로 삼고, 바깥 committed 전제도 조회하여
fold된 prerequisite와 남은 형제 위치를 계속 안내한다. 안내는 위치와
규칙 선택만 제공한다. 바인딩은 매번 실제 target lhs 매칭으로 만들고, 관측된 출력·
전제 환경을 target 중간항에 삽입하지 않는다. builtin·산술·list도 실제 target 단계다.

문맥은 불변 인자로 전달한다. 후보·조건이 실패하면 바인딩, 부분 trace와 문맥을
함께 이전 대안으로 돌린다. consumer는 0단계 및 모든 중간항에서 실제로 검사하며,
중첩 위치는 조건 슬롯과 실제 자식 위치를 붙인다. 성공 cache는 정확한 raw 시작항과
전체 경로를 보관하고 재사용 시 replay한다. gensym 상태가 다른 항에는 기존 target
경로를 그대로 쓰지 않는다. source의 cache origin은 다른 상태에서도 안내로 읽을 수
있지만, raw 상태나 이름을 수정하는 권한은 없다. TIME_LIMIT은 불가능으로 memo하지 않는다.

sorted는 기존 순수 Analysis 구성기·검증기를 유지한다. raw와 sorted 검증기는 안내의
후보 선택이나 결과값을 증명 단계로 신뢰하지 않는다. 저장 증인은 별도 프로세스에서
입력·정확한 규칙/정렬·조건·적용 위치·constructor 정상형·decode를 재검사하고,
같은 archive의 interpreter 출력과 비교한다. canonicalization은 이 최종 값 비교에만 쓴다.

## 비용 개선과 단일 변수 실험

원자료는 `_test/interp-guided-handoff-20261203-232149/`다. 기존 파일을 덮어쓰지 않았다.
입력은 routing이며, 네 export의 `derivation.json`(679,955,531 bytes), `start.term`,
`rules.tsv`는 각각 SHA-256이 같다. streaming 비교 두 export의 `guide.json`도 같다.

| 변경한 변수 | 실행 | guide 생성 초 | archive 초 | export 프로세스 wall 초 | 최대 RSS GiB |
|---|---|---:|---:|---:|---:|
| 입력 digest 방식 | 기존 전체 문자열 | 76.232 | 49.098 | 147.882 | 9.181 |
| 입력 digest 방식 | 공유 구조 digest | 6.667 | 40.607 | 68.996 | 10.283 |
| archive IO | buffered | 7.901 | 41.061 | 76.816 | 10.100 |
| archive IO | streaming | 11.885 | 57.791 | 94.313 | 8.327 |

기존 guide는 같은 큰 입력을 호출마다 문자열로 다시 펼쳤다. 새 방식은 자식의 내용
hash를 물리적으로 공유된 항마다 한 번 계산한다. 구조가 같은 독립 항도 동일한 digest를
얻는다. digest는 안내 검색키이며 증명 매칭은 실제 항으로 수행한다. 파일 크기를 줄이거나
target 규칙을 생략한 개선이 아니다. 첫 비교에서 안내 시간이 크게 줄었지만 RSS는 늘었다.

archive는 큰 JSON 문자열을 중간에 보관하는 대신 파일로 쓰고, 그 파일을 다시 독립
load/decode/audit한다. decode와 audit 양쪽의 content digest 검사를 유지한다.
불변 abstract archive에서 완결 audit의 root 결과만 재사용하므로 `check` 뒤의
`root_calls`가 전체 value/reference 검사를 다시 수행하지 않는다. 새 파일 load는
항상 다시 검사한다. 참조 무결성·값 구조 검사는 생략하지 않았다.

streaming 비교에서는 최대 RSS가 낮아졌으나 wall은 늘었다. 시간 개선으로 계산하지
않는다. unrelated solver 부하 아래 각 1회 측정이고, 같은 IO 비교에서도 guide 시간은
7.901→11.885초로 달라졌다. 반복 통계나 부하가 통제된 속도비를 주장하지 않는다.
archive 본체는 여전히 크며, 상세 scope를 저장하는 guide도 이전보다 커졌다.
최종 routing은 archive 679,955,531 bytes와 guide 61,293,280 bytes를 저장했다.
앞 두 행의 archive 구간은 최종 파일 쓰기 전 encode/decode/check이며, 뒤 두 행은
파일 쓰기를 포함한다. 각 비교 쌍 내부의 계측 범위는 동일하다.

manifest에는 수집 설정을 명시하고 include tree의 경로와 파일 내용 digest를 결속했다.
replay는 현재 입력·설정·include 내용과 저장된 manifest를 대조한다. 설정 변경 및
include digest 변조 거부를 별도 프로세스에서 검사했다. 컴파일러와 decoder 등 공유
구현의 정당성까지 독립 증명한 것은 아니다.

## 최종 case study

같은 기록으로 2/10/30초 예산을 각각 실행했다. toy만 2초 한 행이다.
소형·복잡 입력의 행을 이전 TSV와 섞지 않았다. 세 값 일치는 toy의 별도 검증이며 P4 두 증인으로 계산하지 않는다.

| 입력 | 예산 | sorted | raw | raw 단계 | 별도 검증 값 비교 |
|---|---|---|---|---:|---|
| toy | 2 | MATCH_FOUND | MATCH_FOUND | 3 | interpreter = sorted = raw |
| empty | 2 | UNRESOLVED | MATCH_FOUND | 25 | interpreter = raw |
| empty | 10 | UNRESOLVED | MATCH_FOUND | 25 | interpreter = raw |
| empty | 30 | UNRESOLVED | MATCH_FOUND | 25 | interpreter = raw |
| typedef | 2 | UNRESOLVED | MATCH_FOUND | 126 | interpreter = raw |
| typedef | 10 | UNRESOLVED | MATCH_FOUND | 126 | interpreter = raw |
| typedef | 30 | UNRESOLVED | MATCH_FOUND | 126 | interpreter = raw |
| action | 2 | UNRESOLVED | MATCH_FOUND | 185 | interpreter = raw |
| action | 10 | UNRESOLVED | MATCH_FOUND | 185 | interpreter = raw |
| action | 30 | UNRESOLVED | MATCH_FOUND | 185 | interpreter = raw |
| routing | 2 | UNRESOLVED | TIME_LIMIT | — | — |
| routing | 10 | UNRESOLVED | TIME_LIMIT | — | — |
| routing | 30 | UNRESOLVED | TIME_LIMIT | — | — |
| parser | 2 | UNRESOLVED | TIME_LIMIT | — | — |
| parser | 10 | UNRESOLVED | TIME_LIMIT | — | — |
| parser | 30 | UNRESOLVED | TIME_LIMIT | — | — |
| entries | 2 | UNRESOLVED | TIME_LIMIT | — | — |
| entries | 10 | UNRESOLVED | TIME_LIMIT | — | — |
| entries | 30 | UNRESOLVED | TIME_LIMIT | — | — |

이전 후보 안내의 typedef/action 경로 108/163단계와 비교하면 현재 선택 경로는
126/185단계로 길어졌다. 각각 실제 규칙으로 독립 검증했으며 최단 경로를 찾았다는 뜻은 아니다.

아래 비용은 각 입력의 30초 행이며 단위는 초다. 공통 export 비용은 각 행에 다시 귀속한다.
행별 wall을 합하면 driver의 실제 wall과 같지 않다. 모든 phase 시간은 원자료의 stage 파일과 export.json에 있다.

| 입력 | 수집 | guide 생성 | archive 저장·decode/check | raw 구성 | raw replay | 전체 wall | RSS GiB |
|---|---:|---:|---:|---:|---:|---:|---:|
| empty | 0.686 | 0.392 | 0.728 | 0.001 | 0.322 | 39.922 | 5.164 |
| typedef | 0.749 | 0.418 | 0.867 | 0.004 | 0.258 | 39.392 | 5.164 |
| action | 0.707 | 0.409 | 0.728 | 0.005 | 0.260 | 39.185 | 5.164 |
| routing | 1.262 | 7.594 | 35.740 | 30.023 | — | 133.362 | 8.333 |
| parser | 1.329 | 3.832 | 32.692 | 30.000 | — | 120.089 | 6.840 |
| entries | 1.280 | 3.437 | 32.639 | 30.003 | — | 119.000 | 7.853 |

| 입력 (30초) | 방문 국소항 | 후보 검사 | 전이 계수 | cache hit | subtrace 추천 | 전제 scope | 중첩 위치 시도 | 반복 기록 추천 |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| empty | 50 | 12 | 61 | 10 | 22 | 2 | 20 | 0 |
| typedef | 476 | 88 | 592 | 37 | 36 | 21 | 25 | 0 |
| action | 881 | 97 | 1004 | 36 | 48 | 29 | 29 | 0 |
| routing | 1621 | 3088 | 4707 | 10 | 84 | 2 | 83 | 0 |
| parser | 1364 | 2574 | 3936 | 10 | 89 | 2 | 88 | 0 |
| entries | 1580 | 3006 | 4584 | 10 | 84 | 2 | 83 | 0 |

방문은 서로 다른 국소항 수, 후보 검사는 root 규칙 후보를 꺼낸 횟수다(활성 경로 재진입으로 적용을 건너뛴 후보도 포함). 전이는 매칭 실패를 포함한 apply 호출과 중간항 replay step의 합이다.
subtrace 추천은 `reductions`에서 문맥에 맞는 규칙 목록을 얻은 횟수, 전제 scope는 consumer가 producer와 다른 전제 문맥으로 들어간 횟수다.
중첩 위치 시도는 기록에서 찾은 위치의 국소 경로 구성을 시작한 횟수다. 이 계수는 성공한 최종 경로의 단계 수가 아니다.
`guide.scoped_hits`에는 RHS 문맥을 이어가기 위한 재조회도 포함하며, 반복 기록 추천은 선택된 source call에 Element ancestry가 있는 조회다.
성공 경로의 실제 유효성은 별도 replay와 회귀의 정확한 단계열로 확인한다.

30초 행의 별도 raw 검증 비용을 더 나누면 다음과 같다. 최초 증인 시간은 구성 루프만,
최초 검증 시간은 공통 export + 구성 프로세스 + 해당 replay 프로세스 wall이다.
후자의 replay에는 입력 대조와 값 비교가 포함된다. 끝의 별도 `compare` 프로세스는
증인과 값을 다시 검사하며, 그 비용까지 포함한 값이 위 전체 wall이다.

| 입력 | 최초 raw 증인 초 | 최초 검증 초 | replay 프로세스 wall 초 | decode 초 | interpreter 값 비교 µs | compare 재검사 초 |
|---|---:|---:|---:|---:|---:|---:|
| empty | 0.000998 | 33.197 | 7.073 | 0.130 | 11.9 | 0.395 |
| typedef | 0.003707 | 33.607 | 5.911 | 0.102 | 13.1 | 0.337 |
| action | 0.005011 | 33.020 | 5.800 | 0.096 | 10.0 | 0.362 |

모든 phase는 `results.tsv`에 각각 기록했다. `serialize_guide_s`는 guide 생성과 archive
저장·재검사·GC를 포함하고 guide JSON 인코딩/쓰기(`guide_write_s`)는 별도다.
최종 복잡 입력에서 guide 쓰기는 0.338/0.383/0.372초, archive decode는
10.442/9.667/9.513초, archive check는 7.795/8.015/7.054초였다(routing/parser/entries).
archive encode/hash/write/decode/check는 각 `stage-*.json`과 `export.json`에도 분리되어 있다.

## routing의 동일 Decls_ok 의무

기존 ground helper 및 consumer 20142를 재사용하고 규칙·시작항·consumer 본체를 다시 대조했다.
같은 엔진에서 안내 모드만 바꿨다.

| 안내 | 결과 | 구성 초 | 방문 | 후보 검사 | 중첩 위치 시도 | 프로세스 wall |
|---|---|---:|---:|---:|---:|---:|
| candidates | TIME_LIMIT | 10.001 | 626 | 2377 | 0 | 41.972 |
| on | TIME_LIMIT | 10.001 | 610 | 1094 | 83 | 41.948 |

두 방식 모두 성공에 도달하지 못했으므로 속도 향상이나 탐색 감소를 입증하지 못했다.
안내의 실제 적용과 기록/메모리 비용 개선은 확인했지만, 복잡 P4의 성공 증인을 늘렸다는 주장은 하지 않는다.

중첩 producer 문맥 수정 전후도 같은 routing 기록/Decls_ok 의무/10초로 재측정했다.
`nested-before`는 TIME_LIMIT, 방문 585/후보 1,044, `nested-after`는 TIME_LIMIT,
방문 580/후보 1,034였다. 둘 다 위치 시도 83이며 성공이나 가속 증거는 아니다.
최종 전체 시작항에서는 위치 시도 83, subtrace 추천 84, 전제 문맥 전환 2를 관측했다.

## 재현 및 남은 의무

최종 원자료와 표는 위 디렉터리의 `final-case-study-v3/`에 저장했다. 각 프로세스의
`command.json`에는 argv/cwd/시작 KST/자원 상태/한도가 있다. 자식 RSS는 16GiB로
제한하고 요구 여유는 18GiB다. 부족하면 기존 작업을 건드리지 않고 15초 간격으로
기록하며 최대 30분 기다린다. 대기는 프로세스 wall 밖이며 driver 전체 wall에는 포함된다.
처음의 `final-case-study/`는 메모리 여유 부족으로 중단된 부분 실행이다. 그 행을 최종
TSV에 섞지 않았다. `final-case-study-v2/`는 중첩 producer 뒤의 문맥 전달을 수정하기
전의 완결 19행이다. 해당 문제는 실패하는 새 회귀로 재현한 뒤 `cc5b8da3`에서 고쳤고,
최종 측정은 v3에서 전체를 다시 실행했다. `run.json`의 HEAD는 `cc5b8da3`이며,
실행 파일 SHA-256은 `17d75eb110f0607a01998aca2f15ecb3a0b8a397bf8f3993cf3a482500de37f5`다.
00:16:41–00:32:02 KST, driver wall 920.912초, 자식 49개 모두 정상 종료였다.
최종 실행에서는 메모리 대기가 발생하지 않았다.

의무 파일은 전체 ground subject/helper/pattern, producer/consumer, source scope,
반복 인덱스·상태·source 위치를 보존한다. scope는 사용한 안내 문맥이며, 미대응 recipe의
정확한 target↔source 대응을 보증하지 않는다. helper 밖에서 한도에 도달해도 `raw-frontier.json`에
마지막 국소 ground 항과 문맥을 저장한다. 이것은 전체 탐색 frontier의 재개 checkpoint가
아니다. `guide.json`의 미대응 조건과 `origins.json`/`provenance.jsonl`을 함께 읽는다.

새 프로세스 구성 재현은 다음과 같다. 출력은 존재하지 않는 새 디렉터리여야 한다.

```sh
TZ=Asia/Seoul _build/default/spectec/test/rewrite/interp_guided_experiment.exe construct \
  _test/interp-guided-handoff-20261203-232149/final-case-study-v3/routing/export \
  _test/routing-subtrace-reproduce 30 on
```

`on`은 직접 subtrace/위치 안내, `candidates`는 같은 엔진의 이전 후보 우선순위 안내,
`off`는 안내 없음이다. raw 규칙·시작항·예산을 고정한 비교에 사용한다.

복잡 입력의 대응은 routing=`basic_routing-bmv2.p4`, parser=`parser-unroll-test3.p4`,
entries=`init-entries-bmv2.p4`다. 각 `budget-N/raw-obligations.json`은 바깥 호출부터
대기 중인 세 조건 경로를 보존한다. 첫 항목은 `$empty_typingContext`→변수
(producer 20139, consumer 20140), 다음은 `$flatten_p4program`→변수(20141),
안쪽 미해결 의무는 `Decls_ok(...)`→`tuple(...)`(20142)다. 앞 두 항목이 독립적으로
실패했다는 뜻은 아니다. 번호는 0부터 센다. raw group의 rule 20288 조건 번호 0/1/2는 proof surface의
순서이며, sorted가 막힌 원래 Analysis guard와 같은 조건 번호로 해석하면 안 된다.

30초 세 입력 모두 마지막 국소항의 head는 `Decls_ok`다. 의무의 source 문맥은
`Program_ok` root이며 관측 상태 구간은 routing 0→38, parser 0→30, entries 0→26이다.
마지막 안내 scope는 `$empty_typingContext` 내부 호출의 source 위치
`5.01-static-env.spectec:13:25-13:35`에 남아 있다. 이 불일치는 정확한
`Decls_ok` source 전제 문맥에 아직 연결하지 못한 부분으로 기록한다.
전체 항·scope는 각 `raw-frontier.json`, 요약은 `obligation-summary.json`에 있다.
P4 sorted의 첫 의무는 전 입력에서 Analysis rule 20288 condition 0,
`isStuckHead($empty_typingContext) = false`이며 해당 head의 정의가 없다.
이 장벽을 우회하는 보충 규칙이나 공리는 추가하지 않았다.

routing guide는 160,875 scopes와 68,669 entries를 가진다. 조건 route 9,901개 중
3,391개는 출처 대응이 미완성이고, source call 4,274개는 직접 후보 대응이 없다.
복합 Reflect 및 생성 helper의 대응이 남았으며, 모르는 경우 enclosing committed scope와
기존 후보 안내로 돌아간다. P4 측정에서 반복 원소 ancestry를 이용한 조회 계수는 0이다.
반복 기록의 직접 사용은 아래 실제 collector 기반 `Add_each` 회귀에서 검증했으며,
P4의 반복 경로를 끝까지 복원했다고 주장하지 않는다.

전체 새 실행과 저장 증인 replay 명령:

```sh
TZ=Asia/Seoul opam exec --switch=spectecx -- dune build --root . -j 1 \
  spectec/test/rewrite/interp_guided_experiment.exe
TZ=Asia/Seoul python3 -B spectec/test/rewrite/run_interp_guided.py \
  --out _test/interp-guided-new-run --rss-limit-gib 16
TZ=Asia/Seoul _build/default/spectec/test/rewrite/interp_guided_experiment.exe replay-raw \
  _test/interp-guided-handoff-20261203-232149/final-case-study-v3/typedef/export \
  _test/interp-guided-handoff-20261203-232149/final-case-study-v3/typedef/budget-30
```

개별 구성/replay 명령도 자원 여유를 확인한 뒤 직렬 실행한다. 실측에 사용한 실제 argv와
한도는 각 프로세스의 `command.json`이다. 기존 routing 의무 비교 명령은
`routing/local-process-{candidates,on}/command.json`에 보존했다.

## 회귀와 저장 파일 감사

`opam` switch `spectecx`, `-j 1`로 아래 검사를 완료했다. 로그는 원자료의
`regression-nested-scope.log` 및 추가 상태 cache 회귀의 `regression-state-cache.log`다.

```sh
TZ=Asia/Seoul opam exec --switch=spectecx -- dune runtest --root . -j 1 \
  spectec/test/rewrite spectec/test/interp/relation spectec/test/interp/context
```

- 실패 후보와 조건 후 rollback, 0단계 consumer 매칭, 모든 중간항 매칭,
  중첩 위치를 붙인 정확한 raw replay 및 서로 다른 gensym 상태의 cache 분리를 검사했다.
- 실제 collector의 `Add_each`는 반복 원소의 subtrace/위치 안내를 사용해 target 규칙으로
  성공하고 replay했다. 실패 후보에서 만들어진 성공 cache origin 재사용과 타입/함수
  인자 특수화도 실제 수집·변환·구성·replay로 검사했다.
- `Add_nested`는 중첩/빈 반복의 인덱스 보존만 검사했다. 그 fixture의 현재 target
  rule 35에서 바깥 list 인자가 inner `Add`에 전달되는 모양을 관측했지만, 성공 경로를
  확인하지 못했고 번역 결함으로 확정하지 않았다. `nested-fixture-rules.tsv`와
  `nested-fixture-guide.json`을 보존했으며 원 규칙은 수정하지 않았다.
- 왼쪽 sibling이 무한 재귀하는 작은 TRS에서 안내 없이 STATE_LIMIT, 기록된 오른쪽
  위치 안내로 정확한 3단계 증인을 확인했다. 중첩 producer의 RHS까지 child scope가
  이어져야 성공하는 별도 3단계 회귀는 수정 전 실패(`nested-scope-before.log`), 수정 후
  성공했다. 이로써 단순 후보 순위 외에 실제 위치·문맥 전달의 사용을 확인했다.
- archive streaming의 저장 바이트 동등성, 독립 load/decode/check와 digest를 다시
  맞춘 dangling-child 파일의 거부를 검사했다.

최종 실행 파일을 사용한 `audit/assessment.json`은 독립 프로세스 14건을 기록한다.
정상 toy의 두 증인/세 값 비교 1건, raw 규칙 밖 단계·잘못된 시작항·누락 단계·
그럴듯한 결과 보고서를 동반한 foreign start, 설정/include 변조, guide missing-child/
cache-cycle, 다른 spec의 archive, 재봉인한 raw 규칙 변경, sorted 규칙 밖 단계/
guide digest/조건 주입의 변조 거부 13건이다. 감사 명령은 다음과 같다.

```sh
TZ=Asia/Seoul python3 -B spectec/test/rewrite/test_interp_guided_driver.py \
  _build/default/spectec/test/rewrite/interp_guided_experiment.exe _test/interp-guided-new-audit
```

비어 있지 않은 P4 typedef의 정상 저장 증인은 최종 측정에서 별도 프로세스로 검증됐다.
추가로 저장 `raw.trace`의 첫 단계 규칙만 20139→999999로 바꾼 새 파일을 replay해
`trace rule index out of range` 거부를 확인했다(`p4-tamper/assessment.json`, 5.587초).

최종 근거 파일은 원자료의 `final-case-study-v3/results.tsv`, `assessment.json`,
`obligation-summary.json`, 각 `export/manifest.json`, `audit/assessment.json`,
`p4-tamper/assessment.json`이다. 집계의 SHA-256은 원자료 동일성 점검용이며
증인의 유효성은 저장 파일을 읽은 독립 checker 결과로 판단한다.
