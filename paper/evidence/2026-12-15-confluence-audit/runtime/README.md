# 매개변수 분할: 실행된 원시 입력 비합류 반례

`$partition_parameterListIR`의 선언된 입력 타입을 만족하는 같은 값에서 두 원본 규칙이 적용되어 서로 다른 정상형을 만든다. **원시 helper 입력에 대한 FALSE이며, 정상 P4 프로그램의 구현 결함은 확정하지 않았다.** [검증 결과](verification.json)는 14개 IL·SL 실행 및 8개 extern P4 타입 검사를 확인한다.

## 같은 입력과 두 경로

입력은 `p = _EMPTY IN BOOL "x" eps`, 매개변수 목록 `[p]`, default 이름 목록 `["x"]`, optional 이름 목록 `["x"]`이다. [실제 wrapper](partition.spectec)는 원본 명세 뒤에 추가되며 기존 선언·규칙을 덮어쓰지 않는다. 원본 `Interp.Value_typecheck.check_values`로 세 인자가 선언된 `parameterIR*`, `nameIR*`, `nameIR*`를 만족함을 확인했다. 여기서 타입 적합성은 P4 의미 타입 검사나 호출자 불변식을 뜻하지 않는다.

원본 `spectec/specs/p4/4-p4-ir/4.1-ir-call-helper.spectec`의 11행 기저식에 따라 꼬리의 분할은 `(eps, eps, eps)`이다.

1. 13–24행 default 절: `"x"`가 default 목록에 있으므로 `(eps, [p], eps)`를 얻는다.
2. 26–37행 optional 절: 같은 `"x"`가 optional 목록에도 있으므로 `(eps, eps, [p])`를 얻는다.

두 결과는 리터럴·생성자·빈 목록·cons·튜플만으로 이루어져 있다. 함수 호출이나 후속 재작성 위치가 없고 두 번째·세 번째 튜플 성분이 다르다. 따라서 값 구문에 대한 원본 규칙 의미에서 다시 합류할 수 없다. 단순한 중간 상태 차이나 한 번의 실행에서 추론한 결론이 아니다.

## 원본 실행기와 관찰 방법

- **그대로의 모든 원본 절, 결정성 검사 켬:** [IL 로그](logs/Audit_overlap-IL-all-true.log)는 절 1과 절 2의 동시 적용을 보고한다. [SL 로그](logs/Audit_overlap-SL-all-true.log)도 두 membership 전제 위치를 보고한다. 결정성 검사는 결과가 같아도 겹침을 보고하므로 이것만으로 비합류를 주장하지 않는다.
- **각 원본 절의 결과 관찰:** [IL default](logs/Audit_overlap-IL-1-false.log), [IL optional](logs/Audit_overlap-IL-2-false.log), [SL default](logs/Audit_overlap-SL-1-false.log), [SL optional](logs/Audit_overlap-SL-2-false.log)는 같은 입력에서 위 두 정상형을 확인한다. 이 실행은 파싱된 메모리 내 AST에서 기저절과 선택 절만 남긴다. 남긴 절의 패턴·본문·전제와 원본 인터프리터는 변경하지 않는다. 따라서 “서로 다른 두 번의 수정 없는 전체 명세 실행”이라고 표현하지 않는다. 원본 실행기는 기본적으로 첫 성공 분기를 선택하므로 두 결과를 모두 관찰하기 위한 제한이다. 원본 전체 규칙의 두 분기가 모두 가능한지는 앞의 결정성 검사와 직접 전제 검산으로 별도 확인했다.
- **겹침 없는 대조군:** default만, optional만, 둘 다 없는 목록은 전체 원본 절 및 결정성 검사를 켠 IL·SL에서 각각 default·optional·given 분할을 반환했다.

[run_partition.py](run_partition.py), [harness/run.ml](harness/run.ml), [harness/build.sh](harness/build.sh)에 명령과 관찰 코드가 있다. 재현 명령은 `bash .../runtime/harness/build.sh`, `python3 .../runtime/run_partition.py`, `python3 .../runtime/verify.py`이다. 실행은 `confluence-audit-20261215` tmux 세션에서 했고 상위 `logs/partition-runner.jsonl`에 진행 로그를 남겼다. 초기 wrapper arity 오류는 [preflight-arity](preflight-arity/README.txt)에 보존했으며 결과 판정에 사용하지 않았다.

## 정상 P4 입력·명세 의도

정상 overload 규칙은 생략한 매개변수에서 `$is_default_parameterIR`와 `$is_optional_parameterIR`로 두 이름 목록을 계산한다 (`4.2-ir-call-overload.spectec:70–88`). `ParameterType_wf/default`는 default initializer가 있는 매개변수에 optional annotation이 없을 것을 요구한다 (`5.03-typing-wellformed.spectec:492–501`). 이름의 유일성도 정상 callable parameter contract에 필요하다. 이 조건들을 만족한 경로에서는 두 목록이 겹치지 않아 위 입력을 만들지 않는다. 이번 원시 witness의 `p`에는 default나 optional 자체가 없고 목록을 직접 주었다.

[extern-results.json](whole-program/extern-results.json)의 P4 프로그램 4개를 원본 IL·SL 타입 검사기로 각각 검사했다. `extern void f(in bit<8> x);`, default-only, optional-only는 모두 성공했고, `extern void f(@optional in bit<8> x = 0);`는 모두 거부됐다. [프로그램](whole-program/extern-both.p4)과 [IL](whole-program/extern-both-IL.stderr.log)·[SL](whole-program/extern-both-SL.stderr.log) 로그를 보존했다. 정의된 일반 함수의 optional-only도 거부되어, 별도 extern 대조군을 사용했다. 이 초기 8개 보조 검사는 [results.json](whole-program/results.json)에 남겼다.

이는 의도된 호출자 조건을 뒷받침하는 증거다. 모든 P4 호출 경로·모든 IR 생산자가 조건을 보존한다는 완전한 도달성 증명은 아니다. 따라서 분류는 **raw_input_only**이며, 이는 지금 입증한 witness의 범위를 뜻한다. 정상 P4에서 이 겹침이 불가능하다는 전역 정리는 아니다. 실제 정상 프로그램 결함은 **미확정**이다. helper의 계약 명시·방어 검사를 고려할 수 있지만 이번 감사에서는 원본을 수정하지 않았다.

원본 명세 103개는 CLI가 읽는 설치본과 모두 일치한다. 실행기·harness·연결 라이브러리 해시는 [verification.json](verification.json)에 저장했다. 어떤 결과도 생성된 CTRS 전체의 합류성이나 accepted P4 전체의 안전성을 증명하지 않는다.

## Claude 이후 추가 확인

중복 이름의 두 매개변수 경로도 extern 함수의 IL·SL 타입 검사로 확인했다. default 이름 `x`와 optional 이름 `y`는 수용하고 두 이름이 모두 `x`이면 `$add_var_t`에서 거부했다. [추가 4회 실행](../claude-adversarial-review/c06-runtime/results.json)과 [처리 근거](../claude-adversarial-review/c05-c06-c08-c09-verification.md)에 기록했다. 이는 한 경로의 추가 확인이며 모든 매개변수 생산자의 도달성 증명이 아니다.

SL 관찰 로그의 `CLAUSE_EXIT 0`을 원본 절 번호로 해석하지 않는다. 선택한 원본 절은 로그 첫 줄의 `BRANCH_OBSERVER`와 harness의 원본 AL 절 필터에 기록되어 있고, 분기별 출력은 `FUNCTION_RESULT`로 비교한다. 원본 전체 규칙의 두 전제 성립은 별도의 IL·SL 결정성 검사와 규칙 자체로 확인했다.
