# 비종료 반례 실행 검증

기존 소스 감사의 FALSE 34개를 원본 IL·SL 인터프리터에서 각각 실행했다. **34개 모두 두 모드에서 반복 경로를 재현했다.** 각 실행은 생성자 호출 32회 진입·반환 0회를 기록했으며, 32번째 진입에서 관찰기가 의도적으로 중단했다. 시간 초과나 메모리 부족을 비종료의 근거로 사용하지 않았다.

| 검사 | 결과 |
|---|---|
| 관계별 IL 실행 | 34/34 반복 재현 |
| 관계별 SL 실행 | 34/34 반복 재현 |
| 각 실행의 관계 입력 타입 검사 | 모두 통과 |
| 경로를 제외한 입력 값의 구조적 동일성 및 반복 규칙 순서 | 모두 통과 |
| 핵심 생성자 심화 실행 | IL·SL 각각 128회 진입, 반환 0회 |
| 재귀 선언을 제거한 대조군 | IL·SL 모두 1회 진입 후 정상 반환 |
| 전체 P4 프로그램의 자기 생성 예제 | 타입 검사에서 거부 |

정의별 4열 표와 실제 입력·호출 로그는 [summary.md](summary.md), 기계 판독 결과는 [results.tsv](results.tsv)와 [verification.json](verification.json)에 있다. 모든 34개를 각각 호출했으며, 하나의 핵심 반례 실행을 다른 관계의 실행으로 대신 세지 않았다.

## 실행 방법과 입력

[하네스](harness/run.ml)는 원래 명세 103개 파일에 [입력 wrapper](inputs/all-witnesses.spectec)만 덧붙여 파싱·타입 검사·알고리즘화를 수행한다. 원본 명세와 평가기 구현은 변경하지 않았다. 기존 `Interp.eval_rel` 및 P4 내장 함수·상태·캐시 정책을 사용하고, 기존 instrumentation API에서 실제 관계 진입/반환과 규칙 선택을 기록한다. 원래 모듈의 builtin/state 설정만 복사해 설치 경로 플러그인 의존 없이 링크했으며, 내장 함수와 평가기는 저장소의 빌드된 라이브러리를 사용한다.

매 관계 진입마다 원본 `Value_typecheck.check_values`로 실제 입력 전체를 선언 타입과 대조한다. `Constructor_call` 입력에서 최상위 문맥의 `PATH` 필드만 제거한 뒤, 값 자체를 `V.eq`로 비교한다. 마지막 8개 진입의 입력이 같고, 사이의 7개 실행 구간에서 관계·규칙 이벤트 순서가 같으며, 경로 길이가 매번 1 증가하고 반환은 없음을 확인했다. 해시 요약은 보조 자료이며 구조적 동등성 검사를 대신하지 않는다.

유한한 생성자 C 정의의 지역 선언에 C를 생성하는 선언을 하나 넣고, 유한한 전역 생성자 맵에 C를 등록했다. 나머지 관계에는 이 생성자 호출을 포함하는 식·선언·리스트 등을 직접 입력했다. 문서의 축약 표기를 실행 가능한 SpecTec 식으로 옮길 때 필요한 helper와 문법 보정은 [입력 설명](inputs/README.md)에 기록했다. SwitchCase 계열의 실행 입력도 동일한 자기 생성 C를 호출하도록 구성했다.

## 비종료 판단의 근거와 범위

32회 또는 128회 반복이라는 유한 실행 기록만으로 무한 실행을 증명할 수는 없다. 이 사례에서는 다음 원본 규칙의 불변식이 실행 결과를 뒷받침한다.

`Constructor_call` → `ControlLocalDecls_inst` → `ControlLocalDecl_inst` → `InstDecl_inst` → `Constructor_inst` → `Constructor_call` 순서로 재귀 호출이 발생한다. 생성자 정의·인수·저장소·전역 맵은 유지되고 `PATH`에 `child`만 추가된다. 다음 재귀 호출 전까지 경로 길이를 제한하거나 검사하는 조건은 없다. 저장소 갱신과 반환 객체 종류 검사는 재귀 호출 이후에 있으므로 도달하지 못한다. 따라서 같은 조건으로 다음 호출을 계속 구성할 수 있다. [독립 검토](review.md)에 원본 규칙 대조와 한계를 기록했다.

실제 IL 추적에서 먼저 선택된 분기는 **`InstDecl_inst/extern`**이다. 기존 문서에서 설명한 `non-extern` 분기보다 앞서 시도되며, EXTERN 객체인지 검사하기 전에 `Constructor_call`에 진입하므로 동일한 비종료가 먼저 발생한다. 원래 비종료 판정은 유지하되 실행 분기 설명은 이 관측으로 보정한다.

이 결론의 범위는 **선언된 문법에 적합한 개별 SpecTec 관계 입력**이다. 임의로 구성한 전역 생성자 맵이 타입 검사된 P4 프로그램에서 도달 가능하다는 뜻은 아니다. [전체 프로그램 실험](whole-program/README.md)에서는 정상 대조 프로그램이 타입 검사·인스턴스화에 성공한 반면, 직접 자기 생성 및 switch 안 자기 호출 예제는 `ConstructorType_ok`에서 거부됐다. 전체 프로그램의 비종료를 재현한 결과로 해석하면 안 된다.

## 재현

저장소 루트에서 다음을 실행한다. 각 사례는 4 GiB 주소 공간, CPU 45초, 벽시계 60초 상한을 두고 순차 실행한다. 관찰기의 호출 횟수 상한에 먼저 도달하면 정상적으로 중단한다.

```sh
sh paper/evidence/2026-12-14-source-termination-audit/runtime/harness/build.sh
python3 paper/evidence/2026-12-14-source-termination-audit/runtime/run_cases.py --mode IL --limit 32
python3 paper/evidence/2026-12-14-source-termination-audit/runtime/run_cases.py --mode SL --limit 32
python3 paper/evidence/2026-12-14-source-termination-audit/runtime/run_cases.py --mode IL --symbols Constructor_call --limit 128
python3 paper/evidence/2026-12-14-source-termination-audit/runtime/run_cases.py --mode SL --symbols Constructor_call --limit 128
python3 paper/evidence/2026-12-14-source-termination-audit/runtime/run_cases.py --mode IL --baseline
python3 paper/evidence/2026-12-14-source-termination-audit/runtime/run_cases.py --mode SL --baseline
python3 paper/evidence/2026-12-14-source-termination-audit/runtime/whole-program/run_cases.py
python3 paper/evidence/2026-12-14-source-termination-audit/runtime/verify.py
```

명세·인터프리터 및 빌드 아카이브 해시는 [provenance.json](provenance.json), 최종 실행 파일과 통합 입력의 해시는 각 실행 JSON 및 [verification.json](verification.json)에 있다. 전체 프로그램 CLI의 설치된 명세 103개도 고정 측정 명세와 바이트 단위로 일치했다. 초기 실패·보정 과정의 로그와 최초 핵심 실행 snapshot은 별도로 보존했으며, 최종 판정은 `runs-all-*-32.json`, `runs-subset-*-128.json`, `runs-baseline-*-32.json`의 실행만 사용한다.
