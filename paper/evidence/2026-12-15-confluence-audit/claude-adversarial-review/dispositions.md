# Claude 지적별 처리

Claude는 승인된 수정 전 snapshot의 398개 정의 표와 394개 대표 그룹의 이유·의존성을 검토했다. [원문](review-text.md), [coverage 대조](coverage.json), [기계 판독 처리 기록](findings.json). 원본 규칙을 다시 연 범위는 원문 §1.3에 명시되어 있고 모든 batch evidence.md 본문·앵커를 독립 검토한 것은 아니다. 후속 보완은 원본 코드와 실행기로 로컬 검증했다.

9개 지적을 아래와 같이 처리했다. 판정은 TRUE 317 / FALSE 1 / UNKNOWN 80으로 유지한다. C07의 부분성 지적은 수용하지만 구체적인 문자열 단축 경로는 반박한다.

| ID | 지적 | 처리와 근거 |
| --- | --- | --- |
| C01 | parsed AST 범위와 원시 타입 값 범위 | 원본 타입 검사·elaboration·CaseP/SubE 매칭의 공통 lemma와 33개 분기/감소 척도를 확인했다. 파서 출처 없이 선언 타입을 통과하는 유한 ground 값으로 증명 범위를 넓혀 TRUE를 유지하고 입력 범위 용어를 통일했다. [c01-verification.md](c01-verification.md) [c01-scope-clarifications.json](c01-scope-clarifications.json) |
| C02 | $bound builtin 계약과 TRUE 의존성 전체 점검 | Arg.set의 VSet.of_list, VSet.union, VSet.elements와 typeId의 text 비교로 중복·순서 처리를 확인했다. TRUE 316개 대표 그룹의 명시적 호출 폐쇄에서 builtin에 도달하는 것은 union_set/rev_를 쓰는 세 그룹뿐이며 미분류 호출은 0이다. TRUE 유지. [c02-c07-verification.md](c02-c07-verification.md) [c02-builtin-sweep.json](c02-builtin-sweep.json) [c02-c07-overrides.json](c02-c07-overrides.json) |
| C03 | 잘못된 의존성과 감소 척도 | 12개 정의의 원본 호출·constructor/guard·재귀 척도를 확인하여 map, numeric conversion, list-tail의 잘못된 설명을 실제 의존성으로 교체했다. TRUE 유지. [c03-c04-verification.md](c03-c04-verification.md) [c03-c04-overrides.json](c03-c04-overrides.json) |
| C04 | $empty_typingContext의 누락된 처리 | cross-review의 map-using 분류는 이 nullary source constructor에 맞지 않았다. source empty_map과 고정 record 구성의 유한 호출을 확인해 명시적으로 처리했다. 같은 잘못된 builtin 문구가 있던 빈 생성자 5개도 정정했다. TRUE 유지. [c03-c04-verification.md](c03-c04-verification.md) [c03-c04-overrides.json](c03-c04-overrides.json) [c04-supplemental-overrides.json](c04-supplemental-overrides.json) |
| C05 | FALSE 행의 실행 전 문구 | 최종 reason/dependencies/evidence를 완료된 원본 입력 타입 검사·겹침 검사·두 정상형 관찰에 맞췄다. batch 초안은 역사 기록으로 보존하고 최종 표는 실행 근거에 연결한다. FALSE 유지. [c05-c06-c08-c09-verification.md](c05-c06-c08-c09-verification.md) [c05-overrides.json](c05-overrides.json) [verification.json](../runtime/verification.json) |
| C06 | raw_input_only의 도달성 한계 | raw_input_only를 입증한 witness의 범위로 명시했다. 추가 extern IL/SL 4회에서 서로 다른 default/optional 이름은 수용하고 중복 이름은 add_var_t에서 거부했다. 정상 P4 결함은 확정되지 않았고 모든 생산자의 도달 불가능성 증명은 남는다. [c05-c06-c08-c09-verification.md](c05-c06-c08-c09-verification.md) [results.json](c06-runtime/results.json) [README.md](../runtime/README.md) |
| C07 | 문자열 치환 부분성과 eager evaluation | 부분성 설명은 수용하되 문자열이 먼저 짧아진다는 구체 경로는 반박했다. 원본 update는 길이 1만 허용하고 ite 양 인자를 먼저 평가한다. IL/SL 18회는 정상 치환 8회와 빈 치환의 단일 문자 요구 오류 10회를 확인했다. 배타 분기·결정적 부분 연산·유한 index 감소로 TRUE를 유지하며 정상 P4 결함은 확정하지 않는다. [c02-c07-verification.md](c02-c07-verification.md) [results.json](c07-runtime/results.json) [replace-text.spectec](c07-runtime/replace-text.spectec) |
| C08 | snapshot에서 확인할 수 없는 증거 | 전송 snapshot 제한을 명시했다. 언급된 로컬 파일은 존재하고 출처·링크·715개 payload 해시를 로컬 검증한다. Claude는 이를 직접 확인하지 않았으며 모든 batch evidence.md 본문을 읽은 것도 아니다. [c05-c06-c08-c09-verification.md](c05-c06-c08-c09-verification.md) [c08-local-files.json](c08-local-files.json) [access-audit.json](access-audit.json) [coverage.json](coverage.json) |
| C09 | SL 관찰 번호와 원본 절 번호 | SL CLAUSE_EXIT 0을 원본 절 번호로 해석하지 않는다. BRANCH_OBSERVER의 원본 AL 절 선택, 같은 입력/두 출력, 선택 전 결정성 검사와 source 전제로 분기를 연결한다. FALSE 근거는 이 제한을 포함한다. [c05-c06-c08-c09-verification.md](c05-c06-c08-c09-verification.md) [Audit_overlap-SL-1-false.log](../runtime/logs/Audit_overlap-SL-1-false.log) [Audit_overlap-SL-2-false.log](../runtime/logs/Audit_overlap-SL-2-false.log) |

## 남은 미확정 범위

UNKNOWN 80개는 부정 판정이나 실제 버그 수가 아니다. 입력 계약·numeric builtin/정규화·fresh-ID 상태·동일 우선순위 선택 등 행별 미해결 근거를 유지한다. 확인된 FALSE는 원시 helper 호출의 두 비합류 경로이고 정상 P4 실제 결함은 확정하지 않았다. 생성된 CTRS 전체 합류성·Church-Rosser·operational termination 증명도 별도로 미확정이다.

## 증거 보존

읽기 전용 Claude 접근과 715개 snapshot 해시는 [access-audit.json](access-audit.json)에 기록했다. 명시적 전송 승인은 [approval.json](approval.json), 실행 설정과 종료 상태는 [launch-config.json](launch-config.json) 및 [status.json](status.json)에 있다. 최종 표의 통합 변경은 [overrides.json](overrides.json)으로 재현할 수 있다.
