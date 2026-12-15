# P4 builtin 전수 감사와 재측정 영향 보고

인터프리터 builtin 선언 **50개**를 elaborated AST와 실제 P4 target 레지스트리로 전수 대조했다. **44개 등록, 6개 미등록**이다. 타입 인자 수·값 인자 수 불일치, 중복 선언·등록, 선언 없는 추가 등록은 모두 0개다. 별도로 분석용 rewrite 파이프라인은 **35개를 지원하고 15개에 규칙이 없다**. 여기서 등록·규칙의 존재와 의미적 동치는 서로 다른 검사항목이다.

## 재측정해야 하는 수

현재 논문 범위는 종료성 868개 정의, CRC 합류성 868개 정의 / 766개 대표 그룹이다. 이전 398개 / 394개는 CRC YES·MAYBE에 대한 별도 source-call 감사 부분집합이며 전체 재측정 분모가 아니다. 아래 표는 기존 제외 기준을 유지한 영향 집합이다.

| 변경 범위 | 종료성 함수 | 종료성 relation | 합류성 함수 | 합류성 relation | 현재 CRC 대표 그룹 |
|---|---:|---:|---:|---:|---:|
| OCaml 인터프리터 구현·등록만 추가 | 0 | 0 | 0 | 0 | 0 |
| `$sort_`의 rewrite 규칙까지 추가 | 1 | 0 | 1 | 0 | 1 |
| 미등록 6개를 rewrite까지 모두 보충 | 2 | 0 | 2 | 0 | 2 |
| 분석용 규칙이 없는 15개를 모두 보충 | 9 | 38 | 9 | 38 | 15 |

`$sort_`의 대상은 **`$select_action`**이다. 미등록 6개 전체를 보충하면 **`$write_bits_from_value`**가 추가된다. CRC의 현재 결과는 각각 MAYBE와 TIMEOUT이다. 두 함수 모두 기존 종료성 표에서는 증명 성공이 있으나, builtin rewrite 규칙을 추가한 이론에는 그 결과를 그대로 이월할 수 없다. 같은 6개 종료성 checker를 유지하면 각각 6회 / 12회 / 282회의 영향 대상 checker 실행이 된다. CRC 1 / 2 / 15는 **현재** 중복 제거 기준이다.

인터프리터 구현만 바꾸면 0인 이유는 rewrite 생성기가 OCaml builtin 레지스트리를 읽어 규칙을 만드는 구조가 아니기 때문이다. `Builtin.rules_of_builtins`와 `Gensym.thread`가 명세로부터 별도로 생성한다. 따라서 OCaml에 sort를 넣어도 rewrite의 sort는 여전히 규칙 없는 기호다. 0은 기존 CTRS에 대한 도구 재측정 수이며, 새 원본 구현의 테스트·종료성/합류성 근거·번역 보존 검토가 불필요하다는 뜻은 아니다.

이 수치는 변경 전 의존성으로 산출한 재측정 계획이다. 실제 패치 후 전체 slice를 재생성해 해시를 비교하고 대표 그룹을 다시 묶어 작업 목록을 확정해야 한다. 생성기 공통 로직까지 바꾸거나 extern 제외 기준을 철회하면 이 표의 변경 가정을 벗어난다. builtin 자체를 새 독립 측정 대상으로 넣는 경우의 추가 분모도 이 표에는 포함하지 않았다.

## 실제 인터프리터 미등록 6개

| builtin | 원본 명세의 호출자 | 현재 측정 영향 |
|---|---|---|
| `$sum_int` | 선언 외 호출 없음 | 없음 |
| `$min_int` | 선언 외 호출 없음 | 없음 |
| `$split_text` | 선언 외 호출 없음 | 없음 |
| `$sort_` | `$select_action`의 두 multiple-match 절 | `$select_action` |
| `$int_to_bits_unsigned` | `$write_bits_from_value` | `$write_bits_from_value` |
| `$int_to_bits_signed` | `$write_bits_from_value` | `$write_bits_from_value` |

아키텍처별 일부 extern을 오류로 거절하는 등록된 eBPF builtin은 이 6개와 구분했다. 전체 함수가 미구현 stub인 등록 항목은 발견되지 않았다. `$bitacc_replace`는 실제로 구현·등록되어 있으므로, 없다고 적힌 오래된 translator 주석을 미구현 근거로 사용하지 않았다. [50개 전수 목록과 실행 근거](interpreter/findings.md), [실제 AST·registry 대조 결과](interpreter/inventory.json).

## 분석용 rewrite 규칙이 없는 15개

위 6개에 더해 **`$max_int`, `$text_to_int`, `$bits_to_int_unsigned`, `$bits_to_int_signed`, `$bitacc_replace`, `$init_objectState`, `$init_archState`, `$eval_extern_function_call`, `$eval_extern_method_call`** 9개가 있다. 이 9개는 인터프리터에는 등록되어 있다. 마지막 4개는 opaque state/extern callback 경계에 해당한다. `$text_to_int`는 실행용 Native Maude에는 별도 위임 구현이 있으나 분석용 CTRS에는 규칙이 없다. `$fresh_typeId`는 별도 Gensym pass에서 규칙을 합성하므로 누락에 포함하지 않았다. [분석/실행 경로별 50개 목록](rewrite/builtin-status.tsv).

동결된 기존 binary·spec으로 `$select_action` slice를 재생성해 기록된 해시와 일치함을 확인했다. 이 slice에는 `$sort_` 호출 두 곳과 연산자 선언은 있으나, sort를 줄이는 방정식은 0개다. 미구현을 단순 문자열 검색으로만 추정한 결과가 아니다. [재생성 증거](rewrite/evidence.md).

## 기존 판정에 대한 의미

`$sort_`의 원본 역방향 의존성은 함수 1개와 dynamic relation 52개다. relation 52개는 기존 extern 관련 제외 집합에 속해 현재 재측정 수에서 빠진다. 미등록 6개의 합집합은 원본 54개이고, 측정 대상은 위 두 함수다. 기존 source-call TRUE 판정 중 이 6개에 의존하는 항목은 없다.

rewrite 누락 15개에는 기존 source-call TRUE인 `$write_value_from_bits`와 `$write_value_field_from_bits_prime` 그룹도 의존한다. 이들은 원본 interpreter에 구현된 숫자 builtin을 근거로 판정했으므로, rewrite 규칙 누락이 source-call TRUE를 곧바로 뒤집지는 않는다. 다만 원본/생성 CTRS의 의미 보존이나 생성 CTRS 전체 합류성의 근거로 확대할 수 없다.

등록 누락 외에 `$min_nat`의 실제 최소값/빈 목록 오류와 rewrite의 항상 0 반환이 다르고, `$strip_prefix`·`$strip_suffix`도 불일치하는 접두·접미 입력에서 원본은 오류이나 rewrite는 잘라낸 문자열을 반환하는 차이를 확인했다. 이것은 미구현 목록과 별개의 의미 불일치이며, 나머지 builtin의 의미 동치를 모두 검증했다는 주장은 하지 않는다. 이번 재측정 수 표는 **규칙 추가** 범위이며 이 의미 불일치 수정까지 포함한 표가 아니다.

## 검증과 보존

- 인터프리터: 50개 AST 선언과 44개 실제 등록, 각 arity 및 runtime membership 대조.
- rewrite: 일반 rule case·Gensym 특수 처리·Native 위임을 구분. 현재 명세 103개와 동결 snapshot 일치 확인.
- 영향: 들여쓴 relation rule과 source의 apostrophe / 측정의 `_prime` 별칭을 포함해 역방향 전이 의존성 산출. 초안의 43개는 별칭 4개를 보정해 **47개**로 정정했다. [영향 분석](impact/), [독립 교차 검토](interpreter/impact-cross-review.md).
- [미등록 6개 영향 대상](missing6-affected-definitions.tsv), [rewrite 누락 15개 영향 대상 47개](analysis15-affected-definitions.tsv), [기계 판독 요약](summary.json).
- 이번 작업은 감사와 보고이며 구현 추가, 원본 수정, 기존 측정 덮어쓰기, 논문 수정, 새 Claude 외부 전송은 하지 않았다. 시작 4,731개 파일의 해시를 보존했고 최종 보존 검증을 별도로 남겼다.
