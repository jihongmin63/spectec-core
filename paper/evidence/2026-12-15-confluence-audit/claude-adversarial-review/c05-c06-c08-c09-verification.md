# C05·C06·C08·C09 로컬 확인

2026-12-15 UTC. Claude 지적을 원본 규칙·원본 실행기·기존 로그와 대조했다. 원본 파일과 승인된 payload는 수정하지 않았다.

## C05 — 확정 반례의 낡은 설명: 수용

`$partition_parameterListIR`의 subagent 초안은 실행 전 상태였다. 최종 행의 `reason`, `dependencies`, `source_refs`, `evidence`를 [원본 실행 증거](../runtime/README.md)와 [검증](../runtime/verification.json)에 맞춰 갱신한다. 통합 코드가 `integration_reason`만 바꾸어 남겨 둔 "executor validation needed" 문구를 제거한다. 과거 batch 초안은 역사 기록으로 보존한다. [변경안](c05-overrides.json).

선언 타입 적합성은 원본 `Interp.Value_typecheck.check_values`로 확인했고, 원본 전체 규칙의 IL·SL 결정성 검사에서 두 전제가 동시에 성립했다. 두 생성자 정상형은 같은 원본 절을 선택 관찰한 실행에서 확인했다. 판정은 FALSE 그대로다.

## C06 — raw_input_only의 뜻과 중복 이름: 범위 명료화 수용

`raw_input_only`는 **현재 반례가 입증된 입력 범위**다. 정상 P4에서 도달 불가능함을 모든 생산자에 대해 증명했다는 뜻이 아니다. 정상 P4 결함은 발견·확정하지 못했으며 전체 도달성은 미확정이다. 따라서 모든 생산자의 부재 증명이 없는 점은 명시적으로 남기고, FALSE의 입력을 정상 P4로 확대하지 않는다.

`ParameterList_ok`는 `spectec/specs/p4/5-typing/5.09-typing-parameter.spectec:105–112`에서 `$add_parameters_t`를 호출한다. 그 함수는 `5.02.1-typing-context.spectec:212–215`에서 앞 매개변수를 넣은 문맥을 꼬리에 전달한다. `$add_parameter_t`는 같은 파일 199–208행에서 `$add_var_t`를 호출하고, LOCAL 절 183–190행의 `~$in_set` 전제는 앞에서 넣은 이름을 다시 넣지 못하게 한다. 이는 중복 이름 배제의 한 구체적 경로다.

Claude 이후에 원본 `spectecx p4 typecheck`로 다음 두 프로그램을 IL·SL에서 각각 검사했다. 실행은 `confluence-c06-20261215` tmux 세션에서 했고 [명령·종료코드·해시](c06-runtime/results.json), [runner 로그](c06-runtime/runner.log)를 보존했다.

| 입력 | IL | SL |
| --- | --- | --- |
| `extern void f(in bit<8> x = 0, @optional in bit<8> y);` | 수용 (0) | 수용 (0) |
| `extern void f(in bit<8> x = 0, @optional in bit<8> x);` | 거부 (1) | 거부 (1) |

중복 입력의 [IL](c06-runtime/duplicate-IL.stderr.log)·[SL](c06-runtime/duplicate-SL.stderr.log) 오류는 `$add_var_t` 호출 위치인 원본 5.02.1:208로 연결된다. 두 입력의 유일한 차이는 두 번째 이름이다. 이번 확인은 extern 함수 경로를 보강하며, action·constructor·control/parser 등 모든 경로를 검증한 것은 아니다. 이는 전형적인 호출자 타입 조건의 의도된 거부 동작이며 새 비합류 반례가 아니다.

## C08 — snapshot에서 빠진 링크: 제한 수용, 저장소 누락은 아님

Claude가 열지 못한 실행 진행 로그·preflight 기록·검토 상태 파일은 로컬에 존재한다. [존재 및 확인 시점 해시](c08-local-files.json)를 남겼다. 외부 전송 범위는 승인된 715개 파일로 고정했으며 모든 로컬 파일을 포함하는 전송은 아니었다. 이 제한을 Claude의 독립 검토 범위에 명시한다. `source-hashes.json`의 103개 명세 대응과 metadata/input 출처는 최종 `validate.py`로 로컬 재검증한다. Claude가 직접 확인한 것으로 표현하지 않는다.

`payload-manifest.json`은 payload 외부의 관리 파일이다. Claude가 읽지 못했지만 launcher는 실행 전 모든 715개 해시를 검사했고, [접근 감사](access-audit.json)는 종료 뒤에도 모든 해시가 같음을 확인했다. Read/Grep/Glob 외 도구는 없었다. 원래 저장소의 절대경로를 잘못 지정한 Read 요청 1건은 `--restricted`로 거부되었고, snapshot 밖 내용을 반환하지 않았다. 접근 감사는 이 거부를 성공한 파일 읽기와 구분해 보존한다.

## C09 — SL 절 번호: 주의점 수용

[SL default 로그](../runtime/logs/Audit_overlap-SL-1-false.log)와 [SL optional 로그](../runtime/logs/Audit_overlap-SL-2-false.log)의 `CLAUSE_EXIT 0`은 구조화된 실행기의 관찰 번호다. 원본 source 절 번호 1·2라고 해석하지 않는다. 각 파일 선두 `BRANCH_OBSERVER kept original clauses 0,1/0,2`, 같은 입력과 `FUNCTION_RESULT` 값, 선택 전 원본 IL 결정성 검사 및 source 전제가 분기를 연결하는 증거다. [harness](../runtime/harness/run.ml)의 필터가 원본 AL 절의 인덱스를 선택한 뒤 SL로 변환한다. FALSE의 두 source 경로 증거는 이 제한을 포함해 유효하다.
