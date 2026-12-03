# Interpreter 성공 기록을 공통 안내로 쓰는 두 증인

2026-12-03 KST. 별도 builder 검토 완료. 사용자 설계 승인 및 구현·case study 지시 수신.
저장소가 `docs/superpowers/`를 제외하므로 기존 rewrite 설계 문서들과 함께 보관한다.

작업 트리: `/root/spectec-core/.worktrees/rewrite-trs-run`

브랜치·기준 커밋: `new-rewrite`, `6895925904f221b6da90b6389a3dd1f08701bf8e`.

## 목표와 고정한 대상

같은 interpreter 성공 실행의 기록을 안내로 사용하여 sorted CTRS와 raw TRS의
증인을 **각각** 구성하고, 저장한 증인을 별도 프로세스에서 검증한다. 한 대상의
성공이나 결과값을 다른 대상의 재작성 단계로 취급하지 않는다.

사용자가 선택한 sorted 대상은 **순수 `Rewrite.compile ~target:Analysis` 결과**다.
정렬은 해당 시스템의 `To_mfe` 분석 선언(`full_maude=true`)과 일치해야 한다.
`run --structural`의 Boolean mirror, `eqg` fallback, stuckness 보충식과 실행용
`:=` 변환은 이 대상에 포함하지 않는다. 조건은 분석 표면의 join 조건이다.

raw 대상은 같은 시작항의 analysis slice에 대한
`Termination.prepare(slice).input.rules`의 **순서 있는 규칙 목록 그대로**다.
`proof_surface`의 binder 복구와 `Unravel`의 조건 스케줄도 현재대로 유지한다.
두 대상 모두 Structural 스칼라를 사용하며 native 연산 위임을 도입하지 않는다.

원 source의 규칙·절·전제 식별은 현재 compiler/interpreter가 실제 받는
**특수화 전 AL**을 기준으로 한다. `eval_il`이라는 디렉터리 이름과 달리 현재
평가기의 규칙·전제는 `Lang.Al`이고 표현식·타입·값은 IL을 공유한다. source 위치와
`Al.Source`의 EL 전제도 함께 보관한다. 별도의 옛 IL 실행을 재구현하지 않는다.

거부 증명, 모든 결과의 동치·유일성, 독립 unsorted 탐색 전략의 완전성은 범위 밖이다.
논문 `/root/spectec-core/paper/sections/validation.tex`는 읽기만 했다.

## 확인된 제한: 현 P4에서는 sorted 완료 기준을 충족할 수 없음

기존 바이너리로 현재 P4의 순수 analysis `Program_ok` slice를 새로 내보냈다.
2026-12-03 16:33:10 KST 시작, 종료 코드 0, 2.688초였다. 결과는 28,845개 규칙,
`Program_ok` 정의 1개, `isStuckHead` 정의 0개, `false`를 좌변 head로 하는 규칙
0개다. 첫 두 조건은 다음과 같다.

```text
isStuckHead($empty_typingContext) = false
isStuckHead($flatten_p4program(p4program)) = false
```

`Crc_surface.fold_premise_binders`가 producer를 접으며 이 guard를 넣는다.
순수 analysis에는 그 head를 제거할 규칙이 없으므로 내부 인자가 줄어도 첫 조건의
왼쪽 head는 그대로다. 오른쪽 `false`와 join할 수 없다. 이는 예산 부족이 아니며,
동일 `Program_ok`를 쓰는 empty·typedef·action·복잡 입력 모두에 적용된다.
P4 프로그램의 거부 증명으로 해석하지 않는다.

raw에서는 `Termination.proof_surface`가 이 두 조건을 각각 producer→새 binder로
복구한다. 그러므로 sorted가 이 지점에서 미해결이어도 raw 구성은 계속할 수 있다.
기존 sorted 결과가 성공했다는 사실은 실행용 보충식이 포함된 다른 표면의 기록이다.

근거:

- 새 [assessment.json](../../../_test/interp-guided-design-20261203-163310/assessment.json),
  [analysis.maude](../../../_test/interp-guided-design-20261203-163310/analysis.maude),
  [정확한 argv](../../../_test/interp-guided-design-20261203-163310/command.json).
- 현재 소스의 `dune build --root . -j 1 spectec/bin/main.exe`도 종료 코드 0이며,
  빌드 후 바이너리 SHA256은 위 export에 사용한 바이너리와 같다
  ([확인 기록](../../../_test/interp-guided-design-20261203-163310/build-verification.json)).
- 기존 `final-v1/routing/bundle/conditions.tsv`: analysis rule 20288의 조건 0·1과
  raw binder의 대응. 조건 2는 `Decls_ok`, raw producer 20141·consumer 20142.
- [crc_surface.ml](../../../spectec/lib/rewrite/crc_surface.ml)의
  `fold_premise_binders` / `rebind_stuck_guards` 및
  [to_mfe.ml](../../../spectec/lib/rewrite/maude/to_mfe.ml)의 실행 모드 분기.

**원래 완료 기준인 비어 있지 않은 P4 입력의 두 성공 증인은 현재 규칙·선택된
표면을 유지하면 충족할 수 없다.** 이 설계는 sorted 미해결 의무를 정확히 남기고
raw 개선을 진행한다. 작은 별도 명세에서 두 검증기를 확인해도 이를 P4 완료로
계산하지 않는다. 표면 변경·추가 공리·원 TRS 규칙 변경은 별도 승인이 필요하다.

## 접근 비교와 제안

사용자가 결정한 interpreter 공통 안내 방향을 다음 표현으로 구현한다.

| 표현 | 장점 | 비용·제약 |
|---|---|---|
| 전체 이벤트 저널을 저장한 뒤 성공 경로 추출 | 모든 실패를 사후 조사 가능 | 실패·중복 값의 저장과 재파싱 비용이 크고 cache 참조를 별도로 해결해야 함 |
| 성공 derivation DAG + 열린 후보 frame + 제한된 실패 진단 | 성공 subtrace 공유, rollback, 두 대상에 같은 입력 제공 | 상세 observer와 source ID가 필요 |

두 번째를 제안한다. 실패 기록은 진단과 실제 지속된 effect 설명에 필요한 범위만
보존한다. 기존 tree 문자열은 clause·iteration을 생략하므로 증명 기록으로 쓰지
않는다. 기존 sorted→raw 방법은 기준 커밋에 남긴다.

## 1. 실행 수집 계약

기존 `event` / `value_event`의 호출·후보·전제·값 생성 관측을 재사용하되,
다음 정보를 제공하는 opt-in 상세 observer를 추가한다. 일반 실행과 tree 출력의
동작은 유지한다. observer가 없을 때 값 직렬화·환경 snapshot을 수행하지 않는다.

- `call_id`, 부모 frame, 호출 위치와 source ID, relation/function 구분,
  실제 입력·출력 value ID, 해소된 타입 인자, 함수 인자와 실제 정의 식별자.
- 선언 순서에 따른 rule/clause index. 익명 rule도 명칭·위치에 의존하지 않고
  `spec digest / definition ordinal / candidate ordinal`로 구분한다.
- 전제·식의 구조적 경로, head 매칭 뒤 환경, 전제 전후 바인딩 delta.
  바인딩 키는 이름뿐 아니라 iteration 차원도 포함한다.
- `IterPr`와 `IterE`의 중첩 경로·원소 번호·입력 stream·수집 결과.
  빈 list·None의 0회 반복도 명시한다. expression/binder 안의 반복도 포함한다.
- 정상 성공, 일반 후보 실패, 평가 예외를 구별한 종료. 예외를 삼키거나 새로운
  interpreter 실패 의미로 바꾸지 않고 원 예외·backtrace를 보존한다.
- cache hit 여부와 실제 cache entry의 성공 `call_id` 참조, entry 생성 당시 및
  호출 전후 state version. fresh builtin 호출·발급 값·순서도 보존한다.

현재 `Rule_enter.at`는 규칙 위치가 아니라 호출 위치이고 rule index가 없다.
`Func_enter`에는 타입 인자가 없으며 `Prem_exit`의 bindings는 완전한 환경 delta가
아니다. 실패 iteration의 `let*`와 예외는 exit 이벤트를 건너뛴다. 이 공백은 tree
handler의 추측으로 메우지 않고 evaluator에서 관측한다.

상세 observer의 data API는 instrumentation 층에 둔다. 수집기는
`lib/cli/rewrite/`에서 이를 rewrite의 `Success_derivation` 값으로 조립한다.
`rewrite` 핵심 라이브러리는 interpreter나 P4 target에 의존하지 않는다.
P4 frontend에는 opt-in 관측을 연결하는 호출 경로를 추가하며 같은 parse 입력,
fresh target state, 기본 cache 및 `check_determinism` 설정을 manifest에 기록한다.

### rollback과 성공 DAG

후보 시작 시 부모의 자식 목록·바인딩·증인 안내 cursor를 snapshot한다. 후보가
성공했을 때만 부모 derivation에 commit한다. 실패·예외 시 후보와 그 이후 전제의
부분 기록을 폐기하고 snapshot으로 돌아간다. 같은 문자열 전제라도 위치로 구별한다.
root 성공과 균형 잡힌 frame 종료를 확인하기 전에는 유효한 derivation을 발급하지
않는다. 잘린 파일·열린 frame·존재하지 않는 참조는 수집 오류다.

다만 **실패 후보 안에서 완료된 성공 호출**이 interpreter cache에 남아 뒤에서
재사용될 수 있다. 이 노드는 성공 archive에 보관하고, 실패한 부모의 성공 자식으로는
붙이지 않는다. 이후 cache hit가 참조하면 최종 DAG의 도달 가능한 archive로 저장한다.
호출이 cache에 저장됐는지는 실제 cache 동작과 결속하며, 입력·출력 값만 보고
추측하지 않는다. 실패·시간 제한·예외는 성공 cache entry가 될 수 없다.

기록 rollback은 interpreter 상태 rollback이 아니다. 실패 후보가 실제로 발급한
gensym을 되돌리지 않는다. 성공 경로 밖에서 지속된 effect는 별도 시간순 진단에
남긴다. determinism 검사 모드라면 첫 성공 뒤의 후보 검사로 성공 노드를 덮어쓰지
않으며, 중복 성공 오류를 정상 root 성공으로 발급하지 않는다.

## 2. source에서 대상 규칙까지 provenance

규칙 본체에 의미 필드를 추가하지 않고 sidecar로 ID와 변환 계보를 관리한다.
관측을 켜고 끈 compiler 출력은 순서·변수명까지 동일해야 한다.

```text
source AL rule/clause/premise/expression ID
  → Defunctionalize clone + concrete def substitution
  → Monomorphize clone + type substitution
  → To_ctrs rule / condition / expression position / iteration helper
  → Gensym hoist + state positions → orient_conds
  → Reflect / Crc_surface fold, split, substitute, reorder, synthesize
  → Analysis rule ID + condition IDs
     ├─ sorted signature + variable sorts + join conditions
     └─ slice → proof_surface rebind → Unravel producer/consumer
```

각 패스의 실제 생성 지점에서 부모 ID, 자식 ID, 위치·치환·조건 순서 변경을 기록한다.
동일한 규칙 두 개를 구조적 equality로 합치거나, 특수화된 이름을 역파싱하여 source를
추측하지 않는다. helper dedup은 여러 source를 가진 노드로 남긴다. prelude,
타입 유도 규칙, collection builtin도 명시적인 생성 origin을 갖는다.

fold되어 head/RHS에 들어간 전제, 삭제된 자명 조건, `isStuckHead`로 대체된
producer, 반사된 sibling guard의 source 집합도 남긴다. 의미를 복원하는 새 규칙을
만드는 것이 아니라 현재 변환의 대응을 기록한다. compiler의 특수화 memo에도
sidecar가 함께 있어야 하며 warm cache에서 provenance가 사라지면 실패한다.

`Unravel.rule_origin`의 연속 raw 규칙 구간·원 condition index는 유지한다.
full Analysis index, slice index, proof condition index, scheduled slot,
raw producer/consumer를 모두 구별한다. 순수 sorted 조건과 proof 조건을 동일시하지
않는다. 어떤 대상 규칙이든 origin이 없으면 누락을 명시하고 조용히 임의 ID를 주지 않는다.

## 3. 두 구성기와 target 항 불변식

두 구성기는 **동일한 저장 derivation digest**와 compiler sidecar를 읽는다.
한 구성기의 출력은 다른 구성기의 입력이 아니다. source 기록은 후보 선택·호출 위치·
반복 순서의 안내이며 target 치환은 현재 target 항을 실제 lhs에 매칭해서 얻는다.
interpreter의 결과나 전제 바인딩으로 target 중간항을 덮어쓰지 않는다.

### sorted 구성기

순수 Analysis 규칙에 대해 정렬된 lhs 매칭 후 조건별 하위 증인을 구성한다.
조건 `s = t`에는 `sσ →* w`와 `tσ →* w`를 저장한다. 두 번째 경로는 항등 경로일
수 있다. 이는 해당 join 조건의 증거이며 raw 조건을 역방향으로 만족시키는 권한은
없다. 어느 방향도 검증된 규칙 단계 없이 결과값으로 대체하지 않는다.

관측된 바인딩은 치환 후보일 수 있으나, lhs와 모든 조건의 증거가 정당화하지 못하는
치환은 채택하지 않는다. 원 `owise`가 남거나 지원하지 않는 정렬·조건 형식이면
임의로 무조건 규칙으로 바꾸지 않고 미해결 의무를 낸다. 현재 P4의 첫 의무는
`isStuckHead($empty_typingContext) = false`다.

### raw 구성기

현재 raw 항에서 producer를 매칭하고 raw 규칙으로 helper를 만든다. 조건 subject의
성공 경로를 재귀적으로 구성하며, consumer를 **0단계와 모든 중간항**에서 검사한다.
defined-symbol 패턴도 미리 정상화하지 않는다. carried 인자는 조건 하위 탐색 중
그대로 유지하고, 중첩 위치는 `p @ [0] @ q`로 올린다.

후속 조건이 실패하면 앞 조건의 다른 경로로 돌아가면서 바인딩·부분 trace를 함께
되돌린다. 모든 단계는 정확한 raw 규칙의 정방향 적용이다. joinability를 이용한
역방향 단계, sorted 전용 보충식, source 결과 직접 삽입은 허용하지 않는다.

### builtin·연산·cache·gensym

prelude·builtin·list helper에는 현재 target 규칙을 고르는 작은 실행 전략을 둔다.
host 산술로 결과를 계산한 뒤 한 단계로 치환하지 않는다. 필요한 실제 규칙 경로가
없으면 source 위치와 ground 의무를 저장한다. 국소 탐색 fallback은 예산을 두고
별도 계측한다. 높은 우선순위 힌트가 실패해도 다른 규칙을 없던 것으로 만들지 않는다.

성공 subproof cache는 규칙·서명 digest, **정확한 ground 시작항(상태 포함)**,
검증된 단계열과 종료항을 보관한다. 값만 cache하지 않으며 TIMEOUT을 불가능으로
cache하지 않는다. 재사용 시 현재 항에서 replay하고 consumer를 중간항에서도
검사한다. 다른 상태에서는 source subtrace를 안내로 삼아 다시 구성한다.

P4는 `Type_wf`, `Type_alpha`, `Cast_expl`, `Cast_impl` 등 일부 호출을 상태 변경 후에도
cache한다. 이런 hit를 같은 effect의 재실행이라고 가정하지 않는다. state가 달라
기존 target subproof를 못 쓰면 현재 상태에서 새 규칙 경로를 구성하거나
`CACHE_STATE_MISMATCH` 의무를 남긴다. source fresh ID와 target 이름의 연결은 안내용
메타데이터뿐이다. 원 항의 이름이나 map 순서를 바꾸지 않는다.

## 4. 저장 증인과 독립 검증

공통 bundle은 spec·input·include·binary·source revision 및 각 artifact의 digest,
source map, 특수화/변환 provenance, 원 value DAG, 성공 derivation과 실제 root
출력, 두 대상의 규칙·서명을 포함한다. 원 value는 타입·함수 값·필드/목록 순서를
보존하는 구조화 형식으로 저장한다. pretty-print 문자열을 역파싱하여 식별하지 않는다.

sorted 증인은 규칙 번호·위치·치환·조건의 재귀적 증명 DAG와 시작/종료항을 저장한다.
raw 증인은 기존 `Trs_trace` 형식을 유지한다. 공유 subproof 표현을 내부에서 써도
raw 검증기에 전달하는 trace는 실제 모든 단계를 가진다.

각 검증 명령은 새 프로세스에서 다음을 수행한다.

1. 같은 source revision·입력을 다시 읽어 compiler 출력과 시작항을 재생성한다.
   derivation root의 입력·출력과 manifest도 결속한다. 입력이 다른 trace를 거부한다.
2. sorted는 정확한 분석 signature·subsort·operator arity·변수 sort를 확인하고,
   lhs 매칭 및 각 조건의 두 방향 경로와 공통 끝항, rhs 치환을 재검사한다.
   signature는 slice만으로 다시 좁히지 않고 full system에서 복구한다.
   모르는 symbol·sort를 `Val`로 허용하지 않는다. sort/kind 구별이 지원되지 않는
   경우에는 검증 성공으로 처리하지 않는다.
3. raw는 새 `Termination.prepare.input.rules`와 digest를 대조하고
   `Trs_trace.replay`로 모든 위치·규칙 적용 및 끝항을 확인한다.
4. 종료항이 ground이며 **명세와 structural 이론이 선언한 값 생성자만** 포함하는지
   검사한다. defined head 부재만으로 ruleless `isStuckHead`를 값으로 인정하지 않는다.
   해당 대상에서의 constructor 정상형, gensym wrapper 및 IL decoding도 확인한다.
5. 각각의 decoded 값과 저장된 동일 interpreter 실행의 값을 최종 단계에서만
   `Of_maude.canonicalize`해 비교한다. 두 target 값이 있으면 세 값 모두 비교한다.

구성기의 힌트 선택 코드는 검증기에서 호출하지 않는다. raw는 기존 독립 replay를
사용하며 sorted 검증기는 certificate checker로 별도 구현한다. 이들은 compiler,
정렬 복구, 인코더/디코더를 신뢰 기반으로 공유하므로 compiler 정당성의 독립 증명은
아니다. 기존 sorted 로그/결과 파일 결속 검사는 새 sorted 증인 검증을 대신하지 않는다.

## 5. 미해결 의무와 결과 분류

의무마다 대상·원 실행 위치·source rule/clause ID·전제/식/반복 경로·call/cache ID,
패스 계보·target 규칙/조건 ID·정확한 ground subject·pattern/공통항 목표·현재 상태,
raw producer/consumer/carried/위치, 부분 증인·탐색 frontier·예산 및 재현 argv를 남긴다.
ground 항은 파일에 완전하게 저장하고 요약에는 head·크기·digest만 표시한다.

`MATCH_FOUND`는 독립 replay와 최종 값 비교까지 통과한 성공 도달 증인이다.
각 대상의 성공·다른 값 관측은 별도 필드이고, 서로 덮어쓰지 않는다. 다른 constructor
값을 만나면 그 증인도 저장·검증해 `DIFFERENT_FOUND`로 기록한다. raw 모양만 다르고
canonical 값이 같으면 불일치가 아니다.

탐색 종료 이유는 별도로 `WITNESS_FOUND`, `UNRESOLVED`, `TIME_LIMIT`, `STATE_LIMIT`,
`PROCESS_TIMEOUT`, `OUTPUT_LIMIT`, `EXECUTION_ERROR`, `VALIDATION_ERROR` 등을 기록한다.
interpreter 일반 거부는 성공 모집단에 넣지 않으며 이번에 target 거부 증명을 시도하지
않는다. 의무 파일의 존재나 빈 탐색 결과를 전체 거부·불가능 판정으로 바꾸지 않는다.

## 6. 변경·삭제 범위

| 영역 | 계획 |
|---|---|
| `instrumentation/api`, dispatcher, `interp/eval_il`, 공유 expression/context/cache | opt-in 상세 관측과 성공 cache entry 참조. 기존 평가·캐시 정책은 유지 |
| `targets/p4/rewrite_frontend.ml`, `lib/cli/rewrite/p4_frontend.*` | 새 수집 경로 연결. target 의존성은 기존 plugin 경계에 둠 |
| `rewrite`의 특수화·To_ctrs·Gensym·Reflect·Crc_surface·pipeline | 의미를 바꾸지 않는 provenance sidecar 및 순수 sorted 서명 조회 |
| `Unravel`, `Trs_run`, `Trs_trace`, `Of_maude` | 기존 raw 규칙·증인·decode 계약 재사용. 필요 시 순수한 조회 API만 추가 |
| 새 `Success_derivation`, provenance, sorted certificate checker, guided constructors | 재사용 로직은 `lib/rewrite/`, 수집/실험 배선은 CLI와 test 영역 |
| `trs_sorted_trace.py`, `extract_trs_guided.py`, `run_trs_guided.py`, `trs_guided_experiment.ml` | 새 수집·구성·replay 드라이버로 교체하고 기존 전용 구현 제거 |
| `trs_guided.py`, 관련 Python 테스트 | raw 매칭·중첩 위치·rollback·consumer 회귀 사례를 새 OCaml 구성기에 이식한 뒤 제거 |
| `test_trs_sorted_trace.py`, Maude 로그 fixture | 폐기한 파서 전용 테스트 제거. 일반 변조·입력 결속·변수 직렬화 검사는 이식 |
| `To_mfe.rule_labels` 옵션 | 새 provenance에서 소비하지 않으면 이번 후속 변경에서 제거. 기본 모듈 출력은 유지 |
| 문서 | `CORE_LOGIC.md`, `todo.md`, 새 실험 보고서 갱신. `TRS_GUIDED.md`의 과거 수치·계약은 보존하고 이력 실행 경로임을 명시 |

새 CLI는 기존 `run --trs` BFS 의미를 바꾸지 않는 별도 실험 executable로 먼저 제공한다.
기존 raw baseline 및 모든 `_test/trs-guided-20261203-1203/` 자료는 그대로 둔다.
메인 트리의 논문·sweep와 실행 중인 termination·Coq 작업은 수정·중단하지 않는다.

## 7. 검증·실험·커밋 단위

1. **수집 계약**: 실제 작은 interpreter 명세로 실패 후보의 성공 하위 호출·바인딩
   rollback, 예외 종료, 중첩/빈 반복, 익명 규칙, 타입/함수 인자, cache hit 및
   실패 후보 유래 cache 참조를 확인한다. 관측 on/off의 원 결과와 fresh 효과가 같아야 한다.
2. **provenance·검증기**: 특수화, Gensym hoist, fold·split·재정렬·helper dedup을
   추적한다. 관측 on/off의 Analysis·Execution 및 exact raw 규칙 순서를 대조한다.
   P4 raw 38,746개와 기존 `rules.tsv`의 바이트 동일성도 확인한다.
3. **작은 성공 명세**: 같은 derivation으로 sorted/raw 두 증인 저장과 별도 replay.
   중첩 조건, 0단계·중간 defined-symbol consumer, 방향성과 joinability의 차이,
   이후 조건 실패 rollback, 성공 subproof cache 및 TIME_LIMIT 후 재시도를 확인한다.
4. **변조 audit**: digest·규칙 번호·위치·끝항·입력·조건 증거·sort·cache 참조·생략 단계·
   규칙 밖 단계·값만 주입한 증인을 실제 파일에서 변조해 검증기가 거부하는지 확인한다.
5. **P4**: empty → typedef → action → routing → parser-unroll → table-entries.
   순수 sorted 첫 의무는 정확히 기록하고 raw는 독립적으로 계속한다. routing에서는
   기존 `Decls_ok` ground 의무부터 분리해 새 안내의 효과를 먼저 측정한다.
6. 의미 있는 구현 단위별 빌드·필요 테스트·변경 파일 포맷 후 후속 커밋을 쌓는다.
   refactor와 feature는 분리하며 reset/amend/rebase하지 않는다. 승인 뒤 작성할
   구현 계획에서 구체적인 명령·파일별 순서를 확정한다.

routing 비교는 새 엔진의 동일 binary·bundle·예산에서 안내 on/off만 바꾼다.
양쪽의 초기 상태는 저장된 동일 `Decls_ok` subject와 consumer이며, 규칙 digest 및
재구성한 초기 helper가 기존 의무와 일치해야 한다. cache·전략·한도는 같게 둔다.
상태 수 단위가 다른 옛 BFS나 0.357초 interpreter baseline과 직접 속도비를 내지 않는다.
추가 cache 최적화를 측정한다면 안내 효과와 별도 실험으로 분리한다.

새 디렉터리만 생성하는 직렬 드라이버를 사용한다. 같은 전략의 2/10/30초 × 6입력
행을 새 TSV에 기록하며, 일부 재측정값을 기존 컬럼에 섞지 않는다. 각 대상 예산을
따로 부여하고 sorted 실패로 raw 실행을 건너뛰지 않는다. 최초 의무가 구조적으로
고정이면 불필요하게 한도를 소진하지 않고 `UNRESOLVED`로 기록한다.

측정 열: setup/parse/compile, interpreter 수집·직렬화, sorted 구성, raw 구성,
각 독립 replay, 각 decode·값 비교, 전체 wall, 최초 후보 증인·최초 검증된 일치 시각,
sorted top-level/조건 내부 단계 수, raw 펼친 단계 수, DAG 크기·cache 재사용량,
후보 시도·고유 국소항·규칙 적용·backtrack 수, peak RSS, 최초 의무와 재현 경로.
새 엔진의 탐색량 정의를 TSV schema에 고정한다. 전체 pipeline 시간은 공통 수집비를
포함하고 target별 시간은 중복 합산하지 않는다. canonical 비교는 한 번의 공통 실행
출력에 결속하며 별도의 재실행 결과로 그 기록을 교체하지 않는다.

진행 파일을 단계 진입/종료에 flush하고 `TZ=Asia/Seoul`을 쓴다. 기존 harness의
process-group RSS 표본 계측, 프로세스 한도와 여유 메모리 사전 확인을 재사용한다.
조사 시점에 solver·Coq 실행이 확인됐으므로 매 실행 직전 다시 확인한다. 다른 작업을
중단해야 하거나 원 규칙을 바꿔야만 진행할 수 있으면 증거·영향 범위를 제시하고 기다린다.

## 승인 범위와 남은 불확실성

승인 요청은 위 수집·provenance·두 구성기·독립 검증·직렬 측정 및 기존 전용 구현
교체다. 새 공리·번역 의미 변경·기존 작업 중단은 포함하지 않는다.

현재 확인된 사실은 순수 sorted의 `isStuckHead` 장벽과 기존 raw 측정 결과다.
interpreter 기록의 수집 비용, raw 탐색 감소량, cache/gensym 차이가 실제 세 입력의
후속 조건에서 만드는 영향은 **미측정**이다. 새로운 안내가 raw의 미해결 조건을
모두 닫는다고 약속하지 않는다. P4의 두 성공 증인이라는 원 완료 기준을 충족했다고
보고하지 않으며, 결과 또는 재현 가능한 미해결 의무를 대상별로 보고한다.
