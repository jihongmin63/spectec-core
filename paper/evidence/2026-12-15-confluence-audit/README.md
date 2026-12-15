# 합류성 감사 — 표·Claude 검토·로컬 재검증 완료

2026-12-15 UTC. 브랜치 `new-rewrite-paper`, HEAD `17746b7bee694c6a5f68c84e3c090171b8490bef`.

**398개 정의 / 394개 대표 그룹의 표 작성 → Claude 읽기 전용 적대적 검토 → 지적별 로컬 재검증을 완료했다. 최종 판정은 TRUE 317, FALSE 1, UNKNOWN 80이다.** 사용자 명시 승인 뒤 고정 snapshot으로 Claude를 실행했으며, 지적 9개 모두 처리와 근거를 기록했다. FALSE는 원시 helper 입력에서 입증했고 정상 P4의 실제 결함은 확정하지 않았다.

[4열 전체 표](summary.md) · [TSV](results.tsv) · [상세 JSON](results.json) · [집계](summary.json) · [검증](verification.json)

## 범위와 판정

표의 TRUE는 **원본 SpecTec 정의의 선언된 타입을 갖는 유한한 ground 값 입력에 대한 source-call 합류성**에 한정한다. 공통 입력 범위는 `finite_ground_declared_typed_values`, 의미 범위는 `original_source_ground_call`로 통일했다. 파서 출처를 가정했던 AST 33개는 원본 타입 검사·생성자 태그·subtype guard로 원시 타입 값까지 근거를 보완했다. partial/stuck 입력이 있을 수 있어 TRUE를 전체 함수의 totality로 해석하지 않는다. 근거는 원본 절의 겹침, 전제 배타성/만족 가능성, RHS와 호출 의존성의 유한 정규화 및 분기 합류 논증이다. 성공한 결과의 유일성만 보인 초안이나 함수형 map 등 더 좁은 미확인 입력 계약에 의존한 항목은 UNKNOWN으로 조정했다. 일반적인 open term·임의 문맥의 재작성이나 생성된 CTRS 전체 합류성은 모든 행에서 별도 UNKNOWN이다. 기록된 `termination_yes`를 CRC의 operational termination 증명으로 대체하지 않았다.

| 도구 결과 | TRUE | FALSE | UNKNOWN | 정의 수 |
| --- | ---: | ---: | ---: | ---: |
| YES | 275 | 0 | 27 | 302 |
| MAYBE | 42 | 1 | 53 | 96 |
| 합계 | 317 | 1 | 80 | 398 |

MAYBE를 FALSE로 간주하지 않았다. TIMEOUT 465개·MEMORY_LIMIT 5개 정의는 이번 398개 대상에 포함하지 않는다. 원래 측정 결과는 그대로 보존했다.

## 확인한 반례와 결함 분류

`$partition_parameterListIR([p], ["x"], ["x"])`, `p = _EMPTY IN BOOL "x" eps`는 같은 선언 타입 입력에서 default와 optional 절을 모두 만족한다. 두 결과 `(eps,[p],eps)`와 `(eps,eps,[p])`는 서로 다른 생성자 정상형이므로 합류하지 않는다. 원본 IL·SL의 결정성 검사와 각 원본 절을 선택하는 메모리 내 관찰 실행, 겹침 없는 대조군 등 14회 실행을 저장했다. 분기 선택 관찰을 수정 없는 전체 명세 실행으로 표현하지 않는다.

분류는 **raw_input_only**다. 정상 호출자가 default/optional 목록을 만드는 규칙과 `ParameterType_wf/default`의 금지 조건을 확인했다. extern의 plain/default-only/optional-only P4는 IL·SL 모두 수용하고, default+optional은 모두 거부했다(8회). 모든 P4 경로의 도달성 배제 증명은 아직 아니므로 **정상 P4 프로그램의 실제 결함은 0건 확정**이다. [반례·실행·적용 범위](runtime/README.md), [검증 결과](runtime/verification.json).

그 밖의 UNKNOWN에는 raw map 계약, numeric builtin/정규화 의존성, fresh-ID 숨은 상태와 alpha 동치, 동일 우선순위 선택의 계약 등이 남아 있다. 이는 80개 실제 결함을 뜻하지 않는다. 의도된 동작의 근거와 미확정 부분을 분리해 보존했다.

## Claude 지적과 후속 실행

[Claude 원문](claude-adversarial-review/review-text.md), [9개 지적별 처리](claude-adversarial-review/dispositions.md), [JSON 처리 기록](claude-adversarial-review/findings.json)을 보존했다. Claude가 열거한 394개 대표 그룹을 실제 배정과 대조해 누락·중복이 없음을 확인했다. 검토는 모든 그룹의 이유·의존성 수준을 포함하며 원본 규칙 재검토는 원문에 명시된 일부다. 모든 batch evidence.md 본문·앵커를 Claude가 독립 재검토한 것은 아니다. 승인된 수정 전 snapshot을 검토한 뒤 보완은 로컬에서 수행했다.

AST 범위, `$bound`의 집합 builtin 계약, 잘못된 의존성·재귀 척도, 빈 문맥 생성자와 FALSE 행의 낡은 설명을 보완했다. TRUE 316개 대표 그룹의 명시적 builtin 호출 폐쇄에서 미분류 호출은 0이며, builtin에 도달하는 세 그룹의 `$union_set`/`$rev_` 계약을 원본 구현으로 확인했다. 최종 57개 대표 기록에 이유·범위 근거·의존성·증거 연결을 보완했고 판정 변경은 없다.

Claude 이후 추가로 정상 P4 이름 조건 4회와 문자열 helper 18회를 IL·SL에서 검사했다. default/optional의 서로 다른 이름은 수용하고 같은 이름은 거부했다. 문자열의 1문자 치환 8회는 성공했고 빈 치환 10회는 길이 1 요구 조건으로 실패했다. 문자열이 먼저 짧아진다는 Claude 예시는 원본 실행으로 반박했다. 이 부분성은 비합류나 정상 P4 버그를 입증하지 않는다. [추가 P4 실행](claude-adversarial-review/c06-runtime/results.json), [문자열 실행과 근거](claude-adversarial-review/c02-c07-verification.md).

## CRC 부가 조건

선택된 394개 원시 로그를 모두 찾아 해시를 기록했다. YES 301개 대표 그룹(302개 정의)의 로그는 전부 locally-confluent를 보고하며, 그중 66개에는 sort-decreasingness 의무가 남는다. 어떤 선택 YES 로그도 전체 Church-Rosser 성공을 보고하지 않는다. ChC의 부가 조건 문구도 별도로 구분했다. [CRC 검토](local-review/crc-conditions.md), [로그 색인](local-review/crc-records.json).

## 검토와 출처

- subagent 배정은 132/131/131개로 중복이 없다. 모두 `gpt-6-sol / high`로 실행했다. 총괄 모델 요청은 `gpt-6-sol / xhigh`였으며, 이 환경의 도구로 총괄 모델 자체를 변경하거나 확인하지는 않았다.
- [batch-01](batches/batch-01/evidence.md), [batch-02](batches/batch-02/evidence.md), [batch-03](batches/batch-03/evidence.md)에 정의별 원본 절과 근거가 있다. 2개 복수 구성원 그룹의 6개 정의도 원본 매핑을 각각 확인해 398행으로 확장했다.
- [독립 교차 검토](local-review/cross-review-01.md), [로컬 지적별 처리](local-review/dispositions.md), [통합 판정 변경](local-review/overrides.json)에 수정 내역을 남겼다. 최종 JSON은 subagent 원래 판정과 통합 이유를 함께 보존한다.
- [provenance.json](provenance.json)의 측정 메타데이터 해시와 `inputs/sources.json`의 20개 캡처 입력 해시가 일치한다. P4 명세 103개는 현재 소스·두 CRC snapshot·이전 감사의 탐색 snapshot과 모두 일치한다. CLI 설치본도 103개 모두 일치한다.
- 적용되는 AGENTS.md는 발견되지 않았다. 시작 시 기존 미커밋 상태와 tracked 파일 해시를 저장했고, 원본 명세·인터프리터·측정·논문 파일을 수정하지 않았다. 종료성 4.5절은 재작업하지 않았다. 기존 HANDOFF.md도 보존했다.

## 재현

`python3 paper/evidence/2026-12-15-confluence-audit/inspect_crc.py`는 원시 기록을 재검증한다. `runtime/run_partition.py`, `runtime/whole-program/run_extern.py`는 실행 증거를 재생성한다. `runtime/verify.py`는 반례와 타입 검사 결과를 검사한다. `assemble.py`는 검토 기록을 4열 표로 통합하고, `validate.py`는 대상·판정·링크·보존 상태를 검사한다. 모든 파일 쓰기는 이 감사 디렉터리 아래로 제한한다.

장시간 작업은 `confluence-audit-20261215` tmux 세션에서 실행했다. `logs/progress.jsonl`, `logs/crc-inspection.log`, `logs/partition-runner.jsonl`, `logs/p4-extern-runner.jsonl`에 진행·실행 로그가 있다. Codex subagent 추론은 협업 도구에서 실행되며 tmux에서 실행된 것처럼 주장하지 않는다.

Claude 실행은 `claude-confluence-audit-20261215` tmux 세션에서 했고, 후속 P4/문자열 검사는 별도 tmux 세션과 해당 runner 로그에 남겼다. [승인](claude-adversarial-review/approval.json), [실행 설정](claude-adversarial-review/launch-config.json), [완료 상태](claude-adversarial-review/status.json), [접근·해시 감사](claude-adversarial-review/access-audit.json)를 보존했다. `claude-adversarial-review/integrate_overrides.py` → `assemble.py` → `validate.py`로 최종 통합·검증을 재현할 수 있다. 원본 실행 재검사는 기존 runtime 명령과 후속 `c06-runtime/run.py`, `c07-runtime/run.py`를 사용한다.
