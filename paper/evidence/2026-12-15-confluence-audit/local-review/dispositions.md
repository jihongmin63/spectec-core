# 로컬 검토 지적 처리

아래는 Claude 검토 전에 작성한 **Codex subagent 교차 검토 및 총괄의 로컬 검토** 지적이다. 이후 실제 실행한 Claude 검토와 지적별 처리는 [별도 기록](../claude-adversarial-review/dispositions.md)에 보존한다. 원본 subagent 판정은 batch 자료에 남기고 통합 변경은 `overrides.json`과 최종 `results.json`의 `subagent_verdict`·`integration_reason`으로 추적한다.

| ID | 지적 | 처리와 근거 |
| --- | --- | --- |
| L01 | CRC YES를 전체 합류성으로 오인할 위험 | 전체 394개 선택 로그를 확인했다. YES 301개 그룹은 모두 locally-confluent 문구, 66개는 sort-decreasingness 의무도 남는다. 모든 최종 레코드의 `global_ctrs_verdict`를 UNKNOWN으로 분리했다. [CRC 조건](crc-conditions.md), [원시 로그 색인](crc-records.json). |
| L02 | 성공 결과 유일성과 합류성의 혼동 | 각 batch에 유한 ground 값 입력의 분기 겹침·전제·RHS 정규화 논증을 보완하도록 요청했다. 미해결 의존성과 범위 축소가 남은 항목은 UNKNOWN으로 조정했다. 모든 TRUE는 source-call 범위이며 open term·임의 문맥의 CTRS 합류성으로 해석하지 않는다. [교차 검토](cross-review-01.md). |
| L03 | 매개변수 분할의 default/optional 동시 분기 | 같은 선언 타입 입력에서 원본 IL·SL이 두 분기 적용을 확인했고, 보존된 각 절은 서로 다른 생성자 정상형을 만든다. 통합 판정을 FALSE / raw_input_only로 변경했다. default·optional 동시 annotation P4는 거부됐으며 실제 정상 프로그램 결함은 미확정이다. [실행 검토](../runtime/README.md), [검증](../runtime/verification.json). |
| L04 | 우선순위 helper가 미해결 `$nat_of_integerValue`에 의존 | batch-03의 `$get_tableEntryPriority`, `$set_priorities_of_tableEntryListIR`, `_prime`을 UNKNOWN으로 수정했다. 관련 숫자 변환·산술 의존성도 UNKNOWN으로 보존했다. [교차 검토](cross-review-01.md), [batch-03](../batches/batch-03/evidence.md). |
| L05 | map 계약을 원시 선언 타입 전체에 확대 | map 구현의 결정성만으로 모든 raw pair-set 값의 원본 의미 계약을 확정하지 않는다. batch-01/02의 해당 항목 및 통합 overrides의 10개 typing-context helper와 7개 관계를 UNKNOWN으로 남겼다. 단일 외부 규칙도 미해결 premise의 결과 합류성을 보장하지 않는다. [overrides](overrides.json). |
| L06 | 다른 batch에 있는 이미 검토된 helper를 몰라 불필요하게 UNKNOWN | `$id_of_parameterIR`, `$name`, 빈 type environment의 원본 절과 유한 생성자 조립을 확인해 batch-02의 6개 항목을 재검토했다. 표는 갱신된 batch 결과를 사용한다. [batch-02](../batches/batch-02/evidence.md). |
| L07 | 숫자 함수에 일괄적으로 붙은 conversion builtin 조건 | `$un_lnot`은 Boolean negation 1절, `$un_plus`는 D/W/S 항등 3절이다. `$bin_eq`는 primitive equality/Boolean 연산과 유한 값 구성요소의 구조 재귀이며 bit-string 변환을 호출하지 않는다. `$bin_ne`는 그 결과의 부정이다. 원본 `3-operations.spectec:55–71,390–484`를 직접 확인해 이 네 항목은 구체적 ground-call 합류 논증으로 TRUE를 유지했다. 이를 유일한 미해결 의존성으로 삼았던 `$match_switchLabelIR_general`도 DEFAULT/비DEFAULT의 명시적 배타 전제와 이 equality 논증을 연결해 통합 TRUE로 복구했다. [overrides](overrides.json). |
| L08 | 원본 전체 실행과 분기 관찰을 혼동할 위험 | 문서에 그대로의 원본 결정성 검사와 메모리 내 절 선택 관찰을 명확히 구분했다. 분기 선택은 파일 수정도 새 규칙 도입도 아니지만, 두 번째 수정 없는 전체 명세 실행이라고 주장하지 않는다. [runtime harness](../runtime/harness/run.ml), [실행 설명](../runtime/README.md). |
| L09 | raw-only witness를 정상 프로그램 버그로 오분류할 위험 | `ParameterType_wf/default`의 optional 금지 및 overload 목록 생성 규칙을 확인했다. extern plain/default/optional 6건 성공, both 2건 거부. 전체 P4 경로의 불변식 증명은 미완료라 실제 P4 결함 0건 확정으로 보고한다. [extern 결과](../runtime/whole-program/extern-results.json). |

후속 Claude C04에서 `$empty_typingContext`의 cross-review flag를 명시적으로 처리했다. 이 정의는 source `$empty_map`과 빈 환경 생성자로 고정 문맥을 만들며 lookup builtin에 의존하지 않는다. TRUE 유지와 같은 문구를 가진 빈 생성자 5개의 수정은 [C03·C04 검증](../claude-adversarial-review/c03-c04-verification.md)에 기록했다.

UNKNOWN은 도구 MAYBE의 부정 판정이 아니다. 추가 증명으로 해소할 수 있는 의존성·계약의 미확정 상태다. 이번 검토에서 TIMEOUT·MEMORY_LIMIT 정의를 감사 대상으로 끌어오거나 FALSE로 바꾸지 않았다.
