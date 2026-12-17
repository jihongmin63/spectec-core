# 4.5절 증분 소스 분석 — 2026-12-17

최신 측정 스냅샷 `paper/data/evaluation-2026-12-15-builtin-rules`에 맞춰 기존 소스 분석을 갱신했다. **기존 표의 합류성 판정은 `$select_action` 한 개가 UNKNOWN → TRUE로 바뀌었다.** `$fresh_typeIds`는 구현된 실행 의미의 결정성 TRUE와 임의 RHS 순서를 허용하는 상태 재작성 모델의 합류성 FALSE를 별도로 증명했다. 기존 표가 어느 상태·순서 의미를 요구하는지 확정되지 않아 해당 표의 UNKNOWN은 유지한다. 미구현이나 실험 부족이 아니다. 기존 종료성 34개 반례와 합류성 1개 반례도 유지된다.

전체 checker나 기존 반례 실행을 반복하지 않았다. 종료성 856개와 합류성 398개(394 checking groups)의 대상 집합은 이전과 같고, 새로 편입되거나 빠진 정의는 없다. P4 명세 103개 파일은 기존 분석과 같으며, 현재 production 소스 524개도 고정된 최신 측정 소스와 일치한다. 유한 ground declared-type 입력, 실패하는 premise와 partial operation, raw duplicate map을 유지했다. fresh의 보충 정리에서는 같은 초기 provider·counter·cache 상태와 정확한 이름 동치를 사용한다. 독립 검토가 이 정리를 기존 표의 TRUE로 대체하는 초안을 기각했으며, 최종본은 명제들을 구별한다. 판정은 소스 논증이며 기계 검증 인증서나 전체 CTRS 합류성 증명이 아니다.

## 다시 검토한 범위

| 분석 | 기존 근거 재사용 | 변경 영향만 확인 | builtin 계약 재분석 | 미결 소스 의미 재검토 |
| --- | ---: | ---: | ---: | ---: |
| 종료성 | 784 | 70 | 2 | 0 |
| 합류성 | 379 | 17 | 1 | 1 |

- `$write_bits_from_value`: 새 `int_to_bits_unsigned/signed`의 width 0·2048·초과 경계와 유한 구조 재귀를 검토했다. checker 최선 결과는 YES → MAYBE지만 소스 종료성은 TRUE를 유지한다.
- `$select_action`: 새 stable ascending sort 계약을 반영했다. 종료성은 TRUE 유지, 합류성은 UNKNOWN → TRUE. 최대 우선순위를 선택할 때 동률 중 입력 순서상 마지막 원소, 최소 우선순위를 선택할 때 첫 원소를 고른다. 속성 중복·잘못된 값·priority 누락은 유일한 성공 경로를 추가하지 않는다.
- `$fresh_typeIds`: 구현된 head→tail 실행에서 모든 가능한 절을 검토해 같은 초기 상태의 결정성을 귀납법으로 증명했다. 반면 tail→head도 허용하는 별도 재작성 모델에서는 입력 2, 초기 counter 0에서 `[FRESH__0,FRESH__1]`과 `[FRESH__1,FRESH__0]`이 나와 합류하지 않는다. 이 두 결과를 기존 표의 미정 의미와 구분했다. 구현 변경과 추가 실행은 없다.
- 나머지 변경 입력은 alias accessor, opaque subtype/표현, 기존 builtin의 분석 규칙 보강에 따른 변화다. 필요한 소스 규칙과 primitive 계약의 유지 여부를 확인했다. `$update_var_e`의 조건식 두 개가 교체된 사실도 별도로 보존했다.

## 갱신된 집계

| 종료성 checker 최선 결과 | TRUE | FALSE | UNKNOWN |
| --- | ---: | ---: | ---: |
| YES | 715 | 0 | 0 |
| MAYBE | 107 | 34 | 0 |
| 합계 | **822** | **34** | **0** |

| 합류성 CRC 결과 | TRUE | FALSE | UNKNOWN |
| --- | ---: | ---: | ---: |
| YES | 308 | 0 | 1 |
| MAYBE | 88 | 1 | 0 |
| 합계 | **396** | **1** | **1** |

CRC의 MAYBE → YES 변경은 `ConstDecl_eval`, `$exit_e`, `$find_type_e`, `$add_var_e`, `$add_vars_e`, `$find_var_e`, `$update_var_e`의 7개다. 모두 기존 소스 TRUE를 유지하므로 소스 판정을 새로 증명한 항목으로 세지 않는다. 기존 FALSE `$partition_parameterListIR`의 반례와 KunJeong issue 480에 대한 귀속도 유지한다.

## 근거와 재현

- [대상·소스·측정 해시 대조](reconciliation.json), [전 항목 작업 분류](decisions.json), [최종 집계](summary.json)
- [종료성 856개 통합 결과](termination-results.tsv), [변경 영향 72개 근거](termination/evidence.md)
- [합류성 398개 통합 결과](confluence-results.tsv), [기존 TRUE 17개 유지 근거](confluence/evidence.md)
- [`$select_action` 새 논증](select-action/evidence.md), [IL·SL 30개 관찰 결과](select-action/runtime/results.json)
- [`$fresh_typeIds` 실행 증명·별도 모델 반례](fresh-typeids/evidence.md), [독립 검토](fresh-typeids/independent-review.md), [코드·기존 기록 검증](fresh-typeids/validation.json), [직전 기록 보존](fresh-typeids/baseline/summary.json)
- [조정자 교차 검토](review.md), [최종 검증](verification.json), [PDF 빌드 기록](paper-build.json)

새 실행은 `$select_action` 15개 경계 사례 × IL·SL 2개 모드의 30개 관찰에 한정했다. 실제 입력 타입 검사와 모든 절을 유지한 determinism 검사를 사용했다. 관련 라이브러리를 다시 빌드한 뒤 실행했으며, 그 소스가 고정된 측정 소스와 같음을 확인했다. 유한 관찰은 보조 근거이고, 일반 판정은 절의 분리와 helper의 유한 재귀 논증에 따른다.

저장소 루트에서 다음 명령으로 집계·보존·원고 표 검증을 재현할 수 있다. 이 명령들은 checker나 기존 반례를 재실행하지 않는다.

```sh
PYTHONDONTWRITEBYTECODE=1 python3 paper/evidence/2026-12-17-section45-incremental/termination/build_results.py
PYTHONDONTWRITEBYTECODE=1 python3 paper/evidence/2026-12-17-section45-incremental/confluence/validate_delta.py
PYTHONDONTWRITEBYTECODE=1 python3 paper/evidence/2026-12-17-section45-incremental/fresh-typeids/validate.py
PYTHONDONTWRITEBYTECODE=1 python3 paper/evidence/2026-12-17-section45-incremental/assemble.py
PYTHONDONTWRITEBYTECODE=1 python3 paper/evidence/2026-12-17-section45-incremental/verify.py
```

기존 감사·측정 자료는 덮어쓰지 않았다. `paper/sections/case-study.tex`의 4.5절과 결론의 관련 문장을 갱신했고, 다른 절의 동시 편집은 보존했다. 갱신 PDF는 [paper/build-section45-20261217/main.pdf](../../build-section45-20261217/main.pdf)에 별도로 생성했다.
