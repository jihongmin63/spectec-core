# 전역 타입 조건 기반 합류성 번역 Implementation Plan

> **For agentic workers:** 구현 단계에서는 superpowers:executing-plans를 사용해
> 작업별로 진행한다. 이 문서는 먼저 의미 보존을 검토하는 조건부 계획이다.
> 지금 구현 승인을 받았다고 해석하지 않는다. 커밋하지 않는다.

**Goal:** 바인더 타입 제약과 kind 중간 계산을 보존하는 외부 JOIN 표면을 마련한다.

**Architecture:** 기존 `Sorted_view`의 전체 서명·변수 타입을 소비하여 모든
원본 변수에 타입 조건을 붙이고, 연산자·서브타입 선언을 타입 판정 규칙으로
옮긴다. 기존 injection exporter와 MFE 경로는 비교 기준으로 유지한다.

**Tech Stack:** OCaml, Dune/opam `spectecx`, Maude/MFE, ARI JOIN, ARIWeb.

**Spec:** `docs/superpowers/specs/2026-11-28-guarded-confluence-design.md`.

## Global Constraints

- 작업트리 `/root/.codex/worktrees/fcd5/spectec-core`, 브랜치 `feat/rewrite-sorted-confluence`.
- 인계 시 HEAD `2b913d6c032afd066f09c42a76ef9a21396b4b58`; 기존 작업 모두 미커밋.
- 기본 체크아웃 `/root/spectec-core`, 다른 작업트리, 기존 결과 TSV는 변경하지 않는다.
- 커밋·push·merge 없음. 한글, `TZ=Asia/Seoul`, 무거운 실행은 직렬.
- JOIN을 matching/oriented로 바꾸거나 innermost 전략을 강제하지 않는다.
- 원본 타입 선언, Maude 입력, 경고 ERROR 차단, 기존 외부 결과 수용 정책을 유지한다.
- 작은 합성 예제는 웹 검증 가능. 실제 사양 외부 전송이나 대형 스윕은 이번 범위가 아니다.
- 테스트 성공과 번역 정리의 증명을 구분한다. NO도 원본 증인 해독 전에는 타깃 NO다.

## Review Focus

1. 하나의 추가 변수가 여러 타입/조건/결과 위치에서 서로 다른 축약으로 만족되는 경우.
2. 잘못된 좁은 타입 대입을 다른 원본 규칙이 타입 검사 없이 축약시키는 경우.
3. kind 항의 sort 회복, 회복 실패, 원래 존재하는 바깥/안쪽 축약 분기 보존.
4. 보조 술어와 tt가 변수 대입에 섞여 원본 값으로 인정되는 경우.
5. 전체/슬라이스 타입 관계 불일치 및 웹 로그의 내부 YES/NO를 최종 판정으로 오인하는 경우.

## 현재 상태와 읽을 자료

- 기존 구현: `sorted_confluence.ml/.mli`, `maude/sorted_view.ml/.mli`, `join_checker.ml/.mli`.
- 기존 계약: `spectec/lib/rewrite/SORTED_CONFLUENCE.md`. 이는 injection 계약이며 새 정리가 아니다.
- MFE 반례: `docs/research/2026-11-28-mfe-binder-soundness.md` 및 인접 evidence 디렉터리.
- 웹 조사: `docs/research/2026-11-28-join-checker-acquisition.md`의 마지막 정정 절.
- 웹 증거: `docs/research/2026-11-28-ariweb-evidence/{results.json,*.ari,*.txt,*.html}`.
- 이전 계획: `docs/superpowers/plans/2026-11-25-sorted-confluence.md`.
- 이전 검증: rewrite/CLI 테스트, main.exe 빌드, 실제 MFE 단일·배치 6사례, impty 골든 통과.
  이는 11-28의 과거 기록이며 새 구현 검증으로 사용하지 않는다.
- 이 세션이 시작한 미완료 검사 작업은 없다. 실행 전 프로세스 상태는 재확인한다.

## Task 1: 의미 보존 계약과 증명 가능성 검토 — 먼저 수행

**Files:** 새 설계 문서, 필요 시 `docs/research/2026-11-28-guarded-confluence-soundness.md`.
**Input:** `Sorted_view`가 복원한 전체 서명/타입, 원본 JOIN 규칙과 kind 의미.
**Output:** 명시적인 원본/타깃 관계 정의, YES 전이 논증 또는 반례, 검사 가능한 지원 조건.

- [ ] 프로젝트 지침과 위 문서를 읽고 현재 git 상태·프로세스·도구를 재확인한다.
- [ ] 원본 변수의 정적 sort 매칭과 kind에서의 문맥 축약을 정의한다.
- [ ] 모든 변수 타입 가드, 전체 연산자 membership 규칙, subsort 규칙을 수식으로 정의한다.
- [ ] 원본 한 단계의 모의와 타깃 JOIN의 원본 반영을 구분해 논증한다.
- [ ] 계산 후 타입 만족, 같은 변수의 다중 조건, 보조 기호 대입을 포함해 반례를 찾는다.
- [ ] 종료성/descent 등 추가 가정이 필요하면 정확히 적고 기존 증거의 적용 범위를 확인한다.
- [ ] 논증 실패 시 구체적 반례와 영향 범위를 보고한다. 정리가 없는데 YES 수용을 열지 않는다.

## Task 2: 작은 의미 회귀 사례 확정 — Task 1과 함께 수행

**Files:** 위 research 문서에 원본·예상 번역·예상 성질을 기록한다.
실행용 합성 사례는 `docs/research/guarded-confluence-cases/`에 저장할 수 있다.
**Output:** 각 사례의 판단 근거와 실측을 구분한 표; 유한 탐색을 일반 증명으로 삼지 않는다.

- [ ] `c:A, p:B->B, p(z:B)->z`에서 p의 가드 유무 하나만 바꿔 잘못된 대입 차단을 확인한다.
- [ ] RHS 및 후속 JOIN에 쓰이는 좁은 바인더, 생성자 패턴 바인더, 반복 변수 사례를 만든다.
- [ ] kind 예 `cons(a,cat(cons(b,nil),nil))`의 List 회복과 회복하지 않는 항을 구분한다.
- [ ] `g(a)->b; f(g(a))->p; f(b)->q`의 두 분기를 평가 순서로 삭제하지 않음을 확인한다.
- [ ] 한 후보 항이 서로 다른 타입의 항으로 갈라지는 경우와 보조 기호가 섞인 치환을 확인한다.
- [ ] 다중 상속과 full/slice `List<Text` 불일치를 확인하고 명세 경계를 유지한다.
- [ ] 필요 시 작은 합성 계만 ARIWeb에 직렬 제출하고 입력·응답·라벨·시간·예산을 보존한다.
- [ ] Task 1–2 결과와 지원 범위·구현안을 보고하고, 구현 지시 전에는 제품 코드를 변경하지 않는다.

## Task 3: 별도 진단용 번역 구현 — 지원 계약과 구현 지시 후

**Proposed Files:** `spectec/lib/rewrite/guarded_confluence.ml/.mli`,
`spectec/test/rewrite/test_guarded_confluence.ml`, 해당 test dune.
공용 ARI 직렬화가 필요하면 기존 `Sorted_confluence.serialize`를 작은
`join_format.ml/.mli`로 추출하고 기존 출력의 바이트 동일성을 검사한다.

**Proposed Interfaces:**
- `Guarded_confluence.encode ~max_rules ~signatures ~edges ~var_sorts sys`.
- `Guarded_confluence.of_system ?max_rules ?sig_rules orig sys`.
- 반환은 `(export, string) result`; `export`는 `ari`, `rules`,
  `membership_rules : int`, `symbol_map : (string * string) list`를 갖는다.
- `Join_format.serialize ~decls rules`는 ARI 문자열과 원본→ARI 심볼 대응을 반환한다.
이 인터페이스는 제안이며 Task 1–2의 결과를 반영해 구현 전 확정한다.

- [ ] Task 2의 해당 사례를 의미 있는 OCaml 회귀로 작성하고 미구현/잘못된 번역에서 실패 확인.
- [ ] 원본 규칙의 모든 변수에 복원된 타입 가드를 중복 없이 생성한다.
- [ ] 전체 선언의 membership/subsort 규칙, 충돌 없는 보조 기호와 영역 제한을 구현한다.
- [ ] kind 중간항 때문에 기존 wrap 검사가 거부하던 경우를 새 계약에 맞게 처리한다.
- [ ] 원본 JOIN·변수 동일성·분기를 유지하고 미지원 입력은 구체적으로 거부한다.
- [ ] full/slice 관계 불일치는 기존처럼 거부한다. 몰래 전역 변을 추가하지 않는다.
- [ ] 새 테스트 및 기존 injection 회귀를 통과시킨다. 자동 YES 승격은 추가하지 않는다.

## Task 4: 대표 입력·웹 검증 및 후속 통합 판단

**Files:** `test_guarded_confluence.ml`, `test_pipeline.ml`, 위 research 문서.
CLI 선택 옵션과 웹 어댑터는 이 단계 결과를 보고 별도 확정한다.

- [ ] impty `$lookup_id_type`, P4 `$join_text`, 기존 `$cast_string`을 로컬에서 번역한다.
- [ ] 규칙 수·타입 규칙 수·ARI 크기·거부 이유를 기록하고 기존 경로와 비교한다.
- [ ] 합성 번역 결과를 ARIWeb 2025 CTRS CO3/CONFident로 시험한다.
- [ ] 웹 선택 경로/한도는 실행 전에 재확인한다. 현재 폼은 1–60초, 처음에는 5초를 사용한다.
- [ ] 폼은 `POST https://ari-web.uibk.ac.at/job`: `property=CR`, `tool`, `problem`, `timeout`.
  라벨은 `CR/2025/CTRS/CO3`, `CR/2025/CTRS/CONFident`; 내부 prover 판정을 최종 판정과 구분한다.
- [ ] 원시 결과와 번역의 건전성 지원 여부를 별도로 기록한다. 기존 TSV에 합치지 않는다.
- [ ] 실제 사양의 웹 제출이나 상시 CLI 통합이 필요하면 정확한 대상과 범위를 먼저 보고한다.

## Task 5: 최종 검증과 인계

- [ ] `TZ=Asia/Seoul opam exec --switch=spectecx -- dune runtest --force spectec/test/rewrite spectec/test/cli`.
- [ ] `TZ=Asia/Seoul opam exec --switch=spectecx -- dune build spectec/bin/main.exe`.
- [ ] `rewrite --ctrs spectec/specs/impty/base/spec.spectec` 출력을 기존 `spec.ctrs`와 바이트 비교.
- [ ] 관련 MFE 경로를 건드렸다면 `mfe_integration.exe`로 실제 단일·배치 6사례 재검증.
  도구 경로는 `/root/spectec-core/spectec/tools/maude/maude`와 `/root/spectec-core/spectec/tools/mfe`.
- [ ] 변경 OCaml만 포맷하고 `git diff --check`, 지원 계약·todo·CORE_LOGIC을 실제 결과로 갱신.
- [ ] 기존 미커밋 변경 보존, 커밋 없음, 기본 체크아웃 미변경을 확인하고 남은 의무를 보고한다.

## 완료 기준

Task 1–2: 방향의 합의와 건전성 증명을 구분한 검토 결과, 반례/실측,
지원 조건 및 구체 구현안을 사용자가 검토할 수 있다.
Task 3 이후: 지원 범위에서 타입 제한·kind 계산·JOIN·분기를 보존하는
별도 진단 표면과 회귀가 있으며, 외부 결과의 원본 전이는 논증된 전제에만
한정된다. 웹 실행 성공만으로 일반 번역 완료를 선언하지 않는다.
