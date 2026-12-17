# SpecTec 번역 경계 독립 정적 감사

이 보고서의 모든 `spectec/...` 경로와 행 번호는 `paper/evidence/2026-12-15-translation-gap-audit-claude/input/` 스냅샷 기준이다. 원본 프롬프트의 여섯 패스를 정적 소스 검토로 수행했다. 테스트, Maude, termination solver, 측정 재실행은 **NOT RUN**이다. 이전 Claude 작업의 최종 보고서는 없으며 그 작업의 reasoning 로그는 읽지 않았다. 원본 manifest의 598개 입력 파일이 스냅샷에 있고 SHA-256이 일치한다는 대조는 상위 작업자가 수행했다. 같은 시점 `spectec/` 소스 572개도 현재 checkout과 일치했으나, 아래 결론의 근거는 오직 고정 스냅샷이다.

## 1. 종합 판단

**새 정적 결함 2건, 이미 알려진 불일치 3건, 이번 패치로 생긴 회귀 확정 0건**이다. 가장 우선할 것은 원시 타입의 `SubE`가 피연산자 전체를 상수 `true`로 지우는 경로(N1)다. 이 경우 실패하던 호출이 성공 조건으로 바뀌고 그 호출의 정의가 의존성 slice에서 사라질 수 있다. 또 하나는 함수 인자 평가의 엄격성을 일반 규칙이 표현하지 않는 경로(N2)다. 실패하는 하위 호출을 사용하지 않는 외부 함수 규칙이 덮을 수 있다. N1은 생성 규칙 수준에서 결과가 명백하다. N2의 Native Maude 실제 정규형은 실행하지 않았으므로 정적 번역 차이와 실행 예상 결과를 구분한다.

기록된 영향 범위는 868개 정의 중 변경 입력 72개(원래 47 + struct alias 의존 21 + opaque 의존 4), termination 작업 432개, CRC 대표 40개, CRC 분할 766개 유지다. 이 수치는 [기존 영향 보고서](../2026-12-15-builtin-completeness-impact/report.md)와 `sweeps/builtin-rules-20261215/postpatch/impact-summary.json`, `affected-definitions.tsv`의 측정 기록이지 이번 감사의 재계산 결과가 아니다. **N1/N2가 그 72개 안에 실제 도달하는지는 미확인**이다. 아래 최소 예시는 새 작은 명세/typed AL 조각이며 P4 전체 측정의 무효 판정을 뜻하지 않는다. 기록된 FALSE는 기존 KunJeong issue 480으로 귀속된 상태를 유지한다. `YES`를 원본 실행 의미나 전역 confluence의 증명으로 확대하지 않는다.

## 2. 발견

### N1 — 원시 타입 `SubE`의 피연산자 평가·의존성 소실

- **분류/중요도/확신도:** 새 발견, 기존 코드의 결함; 높음 / 높음(생성 CTRS의 정적 차이). 이번 15 builtin 패치에 의해 생긴 회귀로 분류하지 않는다.
- **정확한 위치:** `spectec/lib/rewrite/translate/to_ctrs.ml:378-391`의 `sub_pred`, `:522-525`의 값 위치 `SubE`, `:1271-1273`의 전제 위치 `SubE`, `:2025-2033` 및 `:2064-2080`의 pruning. 원본 의미는 `spectec/lib/interp/runtime/expression.ml:381-384`, 부분 builtin의 실제 계약은 `spectec/targets/p4/builtins/ints.ml:18-26`이다.
- **최소 트리거(typed AL AST):** `BuiltinDecD max_int : int* -> int`을 선언하고, `probe(): bool`의 단일 절에 `IfPr {cond = SubE(CallE(max_int, [], [ExpA(ListE [])]), NumT IntT); role = Condition}`와 결과 `BoolE true`를 둔다. `max_int([])`의 타입은 `int`이므로 `SubE` 비교는 허용된다. `spectec/lib/pass/elaborate/elaborate.ml:917-931`은 두 타입의 비교 가능성을 검사하고, `spectec/lib/lang/al/types.ml:42-58`은 이 전제를 AL에 보존한다. 동일 문제는 `IdxE([], 0)`처럼 실패 가능한 `int` 식에도 성립하여 특정 신규 builtin에만 의존하지 않는다.
- **기대/번역:** interpreter는 `SubE`에서 먼저 `eval_exp ctx exp`를 수행한다. `max_int([])`는 `Error("max_int: the list is empty")`를 돌려주므로 전제가 성공하지 않는다. 번역기는 `NumT IntT`에 대해 `sub_pred`가 입력 `x`를 사용하지 않고 `true`를 반환하므로 전제는 `true = true`가 된다. 값 위치에서도 `SubE(...)` 전체가 `true`로 바뀐다. `CallE(max_int, ...)` 참조가 규칙에서 지워져, 다른 호출이 없다면 `prune_unused`가 builtin 정의까지 제거한다.
- **호출 불변식 재확인:** `spectec/lib/rewrite/pipeline.ml:8-16,32-50`의 defunctionalize/monomorphize는 `SubE`를 선행 평가하지 않는다. 특히 `spectec/lib/rewrite/translate/monomorphize.ml:126-140`은 `SubE`의 하위식을 재귀 보존한다. `spectec/lib/pass/algo/partialbind.ml:127-142`는 synthesized `SubE`도 `IfPr`에 만든다. `To_ctrs.conds_of_prem`의 특수 분기가 `term e`를 먼저 호출하지 않기 때문에 하위 호출은 조건식·의존성 목록 어디에도 남지 않는다. 이후 `Reflect`나 `To_maude`가 사라진 호출을 복구할 경로는 없다.
- **모드/범위:** Analysis 구조 CTRS 및 Native 실행 모드 모두 같은 `To_ctrs` 출력을 받는다. Analysis에서는 checker가 보게 되는 조건·slice가 원본과 달라지고, Native에서는 실패해야 할 전제가 성공할 수 있다. 현재 72개 정의 및 그 외 868개에 대한 실제 도달 수는 미계산이다. 제외된 extern 평가를 근거로 삼지 않았다.
- **최소 회귀시험 — NOT RUN:** 위 작은 명세를 interpreter와 Native Maude에서 각각 평가해 interpreter `Error`, Native도 실패/`Stuck`이어야 한다고 검증한다. 같은 명세의 Analysis 생성 규칙에 `max_int` 참조나 그에 상응하는 선행 값 검사가 남고, `probe` slice에 그 정의가 포함되는지도 확인한다. `SubE(NumE 3, int)`가 정상 `true`인 양성 대조군을 둔다.
- **좁은 수정 방향/미확정:** 원시 타입 정적 참 판정을 유지하더라도 피연산자가 값으로 평가됨을 먼저 보장하는 명시적 조건/시퀀싱을 넣고, 값 위치에서도 동일 성질을 보존해야 한다. 조건만 `true`에서 다른 상수로 바꾸는 수정은 부족하다. 실제 P4 호출 빈도와 Maude 검증 결과는 확인하지 않았다.

### N2 — 외부 함수 규칙이 실패한 하위 인자를 소비할 수 있음

- **분류/중요도/확신도:** 새 발견, 기존 코드의 별도 strictness 경계; 높음(원본 실행 의미), CTRS 생성 차이는 높음·Native 실제 정규형은 중간 확신. N1과 공통 주제는 실패 보존이지만, N1은 `SubE`가 식과 의존성을 지우는 특수 분기이고 N2는 일반 함수 호출의 인자 평가 순서를 표현하지 않는 규칙 매칭이므로 별도 집계한다.
- **정확한 위치:** 원본 호출의 선행 평가 `spectec/lib/interp/eval_il/interp.ml:252-256`, `spectec/lib/interp/runtime/expression.ml:393-397,419-422`; 부분 호출 계약 `spectec/targets/p4/builtins/ints.ml:18-21`; 번역 `spectec/lib/rewrite/translate/to_ctrs.ml:545-548,1968-1984,2064-2080`; Native 출력 `spectec/lib/rewrite/maude/to_maude.ml:164-176,765-775`와 `spectec/lib/rewrite/maude/builtin_native_numbers.ml:7-16,45-47`; 정규형 판정 `spectec/lib/rewrite/maude/maude_run.ml:56-63`.
- **최소 트리거(typed AL AST):** `ignore(x:int):int = 1` 한 절과 `probe():int = ignore(max_int([]))` 한 절을 둔다. `probe` 절에서 `max_int`가 명시적으로 참조되므로 `prune_unused` 및 Native delegation 발견 단계에서 그 연산자가 빠지지 않는다. `max_int([])`는 위와 같은 실제 P4 등록 builtin이다.
- **기대/번역:** interpreter의 `invoke_func`는 `eval_args`를 마친 후에야 `ignore`를 호출하므로 `probe()`는 빈 `max_int`에서 실패한다. 생성 CTRS에는 조건 없는 `ignore(x) -> 1`과 `probe() -> ignore($max_int(nil))`이 있다. 구조 규칙의 변수 `x`는 정의된 기호가 머리인 `$max_int(nil)`에도 대입될 수 있다. Native aggregate에는 `max_int(nil)` 방정식이 없고 `cons` 경우만 있다. `To_maude.print_rule`은 `ignore` 규칙의 LHS 인자에 값/실패 가드를 추가하지 않는다. 따라서 방정식 수준에서는 외부 규칙이 하위 stuck 호출을 버리고 `1`에 도달하는 경로가 있다. 정규형이 `1`이면 `Maude_run`의 남은 정의 기호 탐지에도 걸리지 않는다.
- **호출 불변식 재확인:** 단순히 외부 시작 term에 undeclared builtin을 끼워 넣는 예가 아니다. `probe`의 RHS가 `$max_int` 참조를 보존하여 `spectec/lib/rewrite/rewrite_system.ml:236-275`의 의존성 폐쇄가 이를 포함한다. `To_maude`의 `isStuckHead` 검사는 조건에서 새 변수를 bind할 때의 최상위 검사(`:77-110`)이지 일반 함수 LHS의 모든 인자를 검사하는 장치가 아니다. Native의 빈 aggregate는 오류 값을 생성하는 대신 irreducible defined head로 남는다. Maude의 실제 순서·정렬 제약을 이 감사에서 실행으로 검증하지 않았으므로 Native 결과 `1`은 **정적 예상**이다.
- **모드/범위:** Analysis CTRS와 termination용 unconditional TRS에는 이 외부 규칙이 들어간다. 이는 원본의 eager 실패 의미와 다른 시스템이며, Analysis가 의도한 보수적 과대근사일 수 있다. 그 자체만으로 기존 termination `YES` 또는 CRC 결과가 잘못됐다고 결론 내리지 않는다. Native에서는 실제 실행 불일치 여부를 별도 확인해야 한다. 현재 72개 및 전체 868개 중 영향 정의 수는 미계산이다.
- **최소 회귀시험 — NOT RUN:** 같은 작은 명세로 interpreter `probe()`가 `max_int` 오류를 내는지 확인하고, Native Maude `probe()`가 `Reduced int(1)`인지 혹은 `Stuck`인지 판별한다. 추가로 `ignore(3)`은 양쪽에서 `1`이어야 한다. Analysis 생성 규칙에서는 실패 가능 인자를 외부 규칙이 흡수하는지 구조적으로 검사한다.
- **좁은 수정 방향/미확정:** Native에서 함수/관계 입력이 값임을 확인하는 조건이나 엄격 평가용 wrapper를 규칙 진입에 적용하되, 정상 입력·패턴 bind·effectful `Gensym` 순서를 보존해야 한다. Analysis는 증명 대상이 원본과 같아야 하는지, 의도적으로 더 넓은 TRS인지 계약을 먼저 명시해야 한다. Native Maude 실제 실행과 P4 명세의 도달성은 미확정이다.

### K1 — `min_nat`의 비어 있지 않은 목록 및 빈 목록 의미 차이

**기존 별도 이슈; 중간 중요도/높은 정적 확신.** `spectec/targets/p4/builtins/nats.ml:25-30`은 `[]`에서 Error, `[3;5]`에서 3을 반환한다. `spectec/lib/rewrite/translate/builtin.ml:706-720`은 `min_nat(xs) -> zero`로 모든 입력을 0으로 만든다. Native의 `spectec/lib/rewrite/maude/to_maude.ml:650-658`도 0 seed fold를 쓴다. 두 모드의 숫자 결과 또는 실패 의미가 원본과 다르다. `[3;5]` 및 `[]`에 대한 interpreter/Native/Analysis 동작 비교가 최소 회귀시험 **NOT RUN**이고, 좁은 수정은 nonempty head seed와 빈 입력 partiality를 각각 맞추는 것이다. 실제 72개 영향 및 이전 측정 결과 변화는 미확인이다. 이는 이번 감사의 새 결함이나 신규 15 builtin 회귀로 세지 않는다.

### K2/K3 — `strip_prefix` / `strip_suffix`의 불일치 입력 성공화

**기존 별도 이슈 2건; 각각 중간 중요도/높은 정적 확신.** 원본 `spectec/targets/p4/builtins/texts.ml:31-58`은 접두/접미가 일치하지 않으면 Error다. 구조 번역은 `spectec/lib/rewrite/translate/builtin.ml:259-265`에서 조건 없이 `drop`/`take`를 만들고, Native는 `spectec/lib/rewrite/maude/to_maude.ml:517-531`에서 조건 없는 문자열 잘라내기를 위임한다. 트리거는 각각 `strip_prefix("abc","x")`, `strip_suffix("abc","x")`; 원본은 실패하지만 번역은 일부 문자열을 산출한다. 각 입력의 원본/Native/Analysis 결과 대조가 최소 회귀시험 **NOT RUN**이다. 좁은 수정은 실제 prefix/suffix 일치 가드 및 불일치의 partiality 보존이다. 72개 정의 도달 여부는 미확인이다. 둘은 이미 기록된 문제이며 새로운 발견으로 집계하지 않는다.

## 3. 실제 소스 검토 범위

| 패스 | 실제 읽은 모듈/범위 | 확인한 producer → consumer 경계 | 남은 한계 |
|---|---|---|---|
| 1 | `spectec/lib/lang/il/types.ml:107-155,248-287`, `lib/lang/al/types.ml:28-75`, `lib/pass/elaborate/elaborate.ml:138-190,915-931`, `lib/cli/rewrite/common.ml:9-11`, `lib/pass/pass.ml:18-25`, `lib/rewrite/pipeline.ml:8-50` | EL/IL/AL 식·전제·정의 → 알고리즘화 → Analysis/Execution 준비 | 전체 parser 문법과 스냅샷에 포함된 P4 `.spectec` 명세 전체는 읽지 않아 완전 조사 아님 |
| 2 | `lib/rewrite/translate/to_ctrs.ml:482-605,1022-1472,1953-2015`, `exp_map.ml`, `defunctionalize.ml`, `monomorphize.ml`, `lib/interp/eval_il/interp.ml`, `lib/interp/runtime/expression.ml` | 식·path·head pattern·premise·relation mode·iter helper·type/def 인자 → CTRS 조건/규칙; interpreter의 평가 순서 | 모든 source 언어 조합의 동적 도달성은 미검증 |
| 3 | `to_ctrs.ml:785-1017,1583-1948,2035-2061`, `reflect.ml:332-645`, `lib/pass/elaborate/elaborate.ml:42-190` | alias/struct/variant/tuple/option/list/opaque 타입과 동등성·부분타입 helper → subtype guard와 equality 호출 | 다형 variant의 모든 생성 사례를 실행으로 검증하지 않음 |
| 4 | `builtin.ml:49-850`, `builtin_numbers.ml`, `builtin_text_sort.ml`, `builtin_ebpf.ml`, `to_ctrs.ml:445-476,1675-1865`, `rewrite_system.ml:190-324`, P4 `builtins/{ints,nats,texts,numerics,lists,maps,sets,ebpf}.ml` 중 관련 계약 | `BuiltinDecD`/등록/비교형 특수화/prime 표기 → 실제 helper head → pruning/slice; 15개 신규 dispatch와 Native 위임 | P4 등록과 모든 builtin 인자의 전체 조합을 기계적으로 census하지 않음 |
| 5 | `pipeline.ml`, `gensym.ml`, `builtin_*`, `maude/to_maude.ml:50-225,241-690,710-989`, `maude/builtin_native_numbers.ml`, `maude/maude_run.ml` | 구조 숫자·문자·상태·fresh와 Native wrapper/위임 → Maude 정규형/stuck 판정 | Native engine 동작과 외부 callback 실험은 NOT RUN |
| 6 | `maude/to_mfe.ml:1-155`, `reflect.ml:950-1703`, `crc_surface.ml`의 binder/guard 경계, `unravel.ml:1-324`, `termination.ml`, `trs_input.ml`, `solver.ml`, `mfe.ml`, `test/rewrite/test_{rewrite,solver,termination_results,builtin_numbers,builtin_text_sort,builtin_ebpf,struct_alias}.ml` | Analysis 조건 순서·서명 → MFE; CTRS 조건 → unconditional TRS → XML/ARI/TPDB; parser의 global verdict/timeout | finite 테스트의 통과 기록은 end-to-end 오류 보존 증거가 아님. 기존 테스트는 직접 builtin 정상/partial 결과를 보지만 N1·N2 조합을 다루지 않음 |

과거 보고서 `paper/evidence/2026-12-15-builtin-completeness-impact/{report.md,rewrite/evidence.md,impact/evidence.md}`, `paper/evidence/2026-12-15-builtin-rule-contract-review/{report.md,implementation-plan.md,alias-accessor.md,implementation/*.md}`와 postpatch 영향 JSON/TSV를 읽고 실제 소스와 대조했다. 이 문서들의 주장만으로 새 결함 여부를 결정하지 않았다. 특히 여섯 builtin은 이전 로컬 interpreter 등록이 없어서 prepatch 실행 oracle이 없다. 승인된 2048 width cap, `split_text : text*`, stable equal-key sort 계약은 그대로 판단 기준으로 썼다.

## 4. empty/fallback/unsupported 분기 목록

| 위치 | 분기와 실제 분류 | 이유 |
|---|---|---|
| `to_ctrs.ml:378-391,522-525,1271-1273` | 원시 타입 `SubE`의 상수 참 — **결함 N1** | 타입 정적 보장만 반영하고 식 평가/실패/참조를 소거함 |
| `to_ctrs.ml:1968-1984`, `to_maude.ml:164-176` | 실패한 하위 인자를 일반 LHS가 흡수 — **결함 경로 N2** | 조건 없는 외부 규칙에 값 검사 없음; Native 실제 결과는 NOT RUN |
| `to_ctrs.ml:571-574,1953-1959` | `DefA -> None` — **정당한 전처리 경계** | `defunctionalize.ml:206-234`가 정의 인자 호출을 이름 붙인 특수화로 바꾼 뒤 데이터 인자만 남김 |
| `to_ctrs.ml:525,1269-1270` | `MatchE` 값 위치에서 피연산자만 반환 — **의심, 현재 미확정** | interpreter는 bool을 반환하지만 검토한 AL producer `lib/pass/algo/partialbind.ml:77-124`는 `MatchE`를 최상위 `IfPr`로만 만들고 해당 분기가 별도 처리함 |
| `to_ctrs.ml:1321,1961-1966` | `ElsePr` 조건 없음/`DebugPr` 무시 — **의도된 경계** | otherwise는 `owise`로 보존; debug 출력은 계산 규칙 밖 부수효과. termination `unravel.ml:134-140,190-197`은 `owise`를 버린 과대근사를 명시적으로 집계함 |
| `to_ctrs.ml:1295-1320,1349-1359` | IterPr 무수집/단일/다중, 흡수된 projection 삭제 — **근거 있는 분기** | helper 생산자와 call site가 같은 spine 정보를 쓰며 projection은 다른 사용이 없을 때만 삭제함. 전 범위 실행 검증은 아님 |
| `to_ctrs.ml:1593-1603,1882-1948` | 추상 type parameter는 `true`, subtype 비회원 complement는 `false` — **계약 주의** | elaborator 비교 가능성 및 멤버 규칙을 재확인했다. nested stuck payload 문제는 N2 계열 후보이나 별도 확정 집계하지 않음 |
| `to_ctrs.ml:2015,2025-2033`, `builtin.ml:810-850` | `BuiltinDecD` 본문 없음, 미도달 helper 삭제 — **정상 설계** | builtin 규칙/Native 위임은 별도 생산. 단 N1처럼 참조가 먼저 소거되면 의도치 않게 정의까지 없어짐 |
| `builtin.ml:49-56,740-749` | 알 수 없는 builtin, set/pair 생성자 부재 시 빈 규칙 — **의심스러운 무진단 fallback** | 현재 확인한 등록 builtin 중 추가 누락을 확정하지 못했다. 미래 선언/등록 누락을 조용한 undefined head로 바꿀 수 있음 |
| `builtin_numbers.ml:24-44,59-69,117-128`, `maude/builtin_native_numbers.ml:7-16,45-49` | 빈 `max_int`, 빈 signed bit list는 정의 없음; Native 본문은 위임 — **계약상 정당** | partiality를 보존하려는 직접 호출 경로. 빈 `min_int` 및 `sum_int`의 0은 승인된 계약. N2는 외부 규칙에서 이를 소비할 때 발생 |
| `to_maude.ml:950-978`, `maude_run.ml:56-63` | no-output 판단/부분타입의 guarded `[owise]`, 남은 defined head의 `Stuck` — **의도된 실패 표현** | 최상위 stuck는 판별하나, 성공한 외부 규칙이 하위 호출을 제거하면 복구 불가 |
| `unravel.ml:146-153,175-199`, `solver.ml:38-49,141-165`, `mfe.ml:210-231` | 조건 순서 불능/자유 RHS 변수는 오류, timeout은 `Timeout` — **정당** | malformed TRS를 승인하지 않고 불완전 출력에서 `NO`를 만들지 않음. `YES`는 완성된 global verdict만 사용 |

## 5. 예방 검증 제안

1. **오류 보존의 쌍방 비교:** 작은 typed AL 명세에서 `SubE(partial_call, int)`를 가드와 값 위치로 각각 만들고, interpreter 실패와 Native `Stuck`을 대조한다. 생성 규칙의 참조 집합에 피연산자의 defined head가 남는다는 독립 assertion을 둔다. 정상 값 대조군도 포함한다. **NOT RUN**.
2. **함수 인자 엄격성:** `probe() = ignore(max_int([]))` 및 `ignore(3)`를 interpreter/Native에 넣어 실패/성공을 각각 비교한다. 단일 builtin 직접 호출 시험에 이 조합을 추가해야 한다. Analysis에서는 과대근사 허용 범위와 원본 의미로의 soundness 방향을 명시하고, 원본 confluence/실행 의미와 동치라고 해석하지 않도록 결과 메타데이터를 붙인다. **NOT RUN**.
3. **참조-정의 head 검사:** 준비된 spec의 `CallE`, subtype/equality/iter helper 참조를 생성 시스템과 대조한다. `BuiltinDecD`를 무조건 요구하는 대신, 계약상 Native 위임·생성자·의도된 opaque/external·사용되지 않는 선언은 허용 목록으로 분리한다. 실제 본문에서 쓰인 call이 번역 도중 사라진 N1은 별도의 식 평가 보존 assertion으로 잡는다. **NOT RUN**.
4. **모드별 계약 및 별칭:** 등록된 builtin과 구조 규칙/Native 위임/`_prime` 별칭을 선언 인자 수·result sort·partial empty 케이스 단위로 대조한다. 별칭을 통해 도달한 helper도 같은 계약을 요구하고, `min_nat`와 `strip_*`는 기존 불일치가 해결되기 전까지 명시적 실패 기대치로 둔다. **NOT RUN**.
5. **checker feed 검증:** 동일 slice의 MFE 규칙/변수 bind 순서와 `Unravel`의 conditional chain을 추적하고 XML·ARI·TPDB 서명에 RHS·조건에서 생긴 symbol이 모두 들어가는지 확인한다. 완료된 global `YES/NO`와 timeout/부분 증명은 분리한다. 이 검사는 원본 의미와의 동치 증명이 아니라 출력 누락과 adapter 오판을 막는 검사다. **NOT RUN**.

## 6. 판단 보류와 후속 확인

- **`MatchE` 값 위치:** `to_ctrs.ml:525`는 분명 bool 의미와 다르지만 현재 조사한 AL producer는 `IfPr` 최상위에만 넣고 `:1269-1270`이 처리한다. 생산 경로가 추가로 없다는 기계적 전수 검사 없이 현재 P4 결함으로 올리지 않는다. `lib/pass/structure/optimize.ml`의 `MatchE`는 OL 구조화 경로이며 rewrite CLI의 `elaborate_and_algorithmize` 경로(`lib/pass/pass.ml:18-25`)와 다르다.
- **다형 subtype 이름:** `to_ctrs.ml:378-391,950-966`이 type argument를 helper 이름에 넣지 않아 보이지만, `lib/pass/elaborate/elaborate.ml:138-190,917-931`의 비교 가능성 검사는 variant field 타입의 동등성을 요구한다. 비교 가능한 well-typed 사례에서 결과 차이를 입증하지 못해 후보로 보류한다. 타입 오류·잘못된 값은 별도 범위다.
- **비회원 variant의 nested stuck:** `sub_complement_defs`는 외부 생성자만 보고 `false`를 낼 수 있다. 이는 N2의 일반적인 strictness 문제로 포괄되며 독립 발견으로 세지 않았다. 먼저 N2의 작은 Native 실행 확인이 효율적이다.
- **명세·측정 연결:** 이 스냅샷에는 P4 `.spectec` 원문이 포함되어 있으나 전체를 읽거나 868개 정의의 동적 실행 자취와 연결하지 않았다. N1/N2가 72개 changed set, 다른 in-scope 정의, 또는 제외된 extern 경로 중 어디에 실제 도달하는지 이번 정적 패스에서는 확정하지 않는다. 이후 작은 회귀시험을 먼저 수행하고, 실제 도달 명세를 찾은 경우에만 해당 입력을 재생성·재측정해야 한다. 이번 감사에서는 어느 것도 실행하지 않았다.
