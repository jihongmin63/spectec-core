# Sorted External Confluence Implementation Plan

> 실행 판정 (2026-11-25): 정렬 내보내기·보수적 지원 검사·CLI 진단 경로까지
> 구현했다. 일반 조건 추가 변수와 실제 로컬 JOIN 도구 검증은 미완료다.
> 현황과 증거: `spectec/lib/rewrite/SORTED_CONFLUENCE.md` 및 실행 디렉터리의
> `progress.md`. 사용자의 지시대로 커밋은 만들지 않았다.

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking. User has already approved implementation in one detached gpt-6-sol xhigh worker; do not ask again. No commits.

**Goal:** Preserve the current order-sorted analysis system when exporting to a local join-CTRS confluence checker.

**Architecture:** A shared sorted analysis view feeds unchanged MFE printing and a checked injection translation. A join serializer and a narrow confluence runner handle external input/output independently of the plain-TRS termination solver.

**Tech Stack:** OCaml, Dune/opam spectecx, Maude/MFE, ARI or COPS join format, one obtainable local join confluence tool.

**Spec:** docs/superpowers/specs/2026-11-25-sorted-confluence-design.md (copy the adjacent approved design.md there in the isolated tree).

## Global Constraints
- Korean, TZ=Asia/Seoul; no commits/push/merge; primary checkout and other worktrees preserved.
- Injection chosen; original join meaning retained. No termination unraveling, raw sort erasure, condition removal, arithmetic abstraction or large measurements.
- Whole-system sort recovery shared by slices. Source YES gated by documented, checked soundness conditions.
- No false claim that a mock tool demonstrates local integration. Serial bounded heavy checks.

## Review Focus
- Condition-only variable substitutions escaping the typed domain (test the concrete witness in the design).
- A diamond canonical path losing one legal narrow match (test both parents).
- Sort-decreasing rewrites inside a context preventing later narrow matches (test a nested case).
- Whole-system versus sliced predicate domains changing semantics (test identical recovered views).
- Tool logs containing intermediate YES, unsupported JOIN or interrupted execution (runner parsing tests).

## Task 1: Evidence and supported semantics
Files: design doc above; docs/research/2026-11-08-confluence-external-tools.md if justified correction; new tests under spectec/test/rewrite.
- [ ] Read the local instructions and approved design; baseline targeted build/tests; record results.
- [ ] Write the source/target reduction and joinability contract and exact support checks; resolve the extra-variable obligation with a proof or a justified explicit limitation, never a blanket unproved theorem.
- [ ] Verify public local-tool availability and accepted join syntax early; record evidence and avoid blocking independent work.
- [ ] Add focused regression witnesses for the five Review Focus cases (owning modules finalized in next tasks).

## Task 2: Shared sorted view
Files: spectec/lib/rewrite/maude/to_mfe.ml/.mli, maude/maude_sorts.ml/.mli, new sorted-system module if a small extraction is needed, spectec/test/rewrite/test_pipeline.ml and dune.
- [ ] Introduce an immutable inspectable sorted view with operator signatures, complete subsort edges and per-rule variable sorts, preserving current MFE recovery order and full sig_rules.
- [ ] Route MFE rendering through that view without semantic/output changes; keep normalized-chain support intact even though the external path doesn't use normalization.
- [ ] Test slice/full typing agreement and byte-identical existing MFE fixtures. Do not guess or improve old recovered signatures silently.

## Task 3: Injection compiler and join serializer
Files: new spectec/lib/rewrite sorted/injection exporter .ml/.mli modules; rewrite.ml/.mli facade; focused tests and dune.
- [ ] Pin subtyping/diamond/sort-decrease/narrow matching/binder examples as tests before implementation.
- [ ] Implement checked translation, consistent specialization, collision-free generated symbols, composition normalization and explicit bounded expansion. Use a direct reference representation first if needed; compact paths only with demonstrated matching equivalence.
- [ ] Reject unsupported input with rule/sort diagnostics. Preserve all original join conditions and same-variable constraints. Encode condition sides at compatible ambient sorts.
- [ ] Emit deterministic ARI (format CTRS join), or the actually obtained tool's equivalent JOIN syntax; never silently change condition kind.
- [ ] Verify small semantic examples and distinguish proof-backed supported outputs from diagnostic-only output, if any.

## Task 4: One local tool and explicit CLI route
Files: new spectec/lib/rewrite confluence adapter/runner .ml/.mli; lib/cli/rewrite/confluence_command.ml; tool README; runner and CLI tests.
- [ ] Reuse Subproc for bounded execution. Use separate join problem contract; keep Solver.problem/termination unchanged unless a minimal general transport extraction is demonstrably necessary.
- [ ] Test executable resolution, accepted JOIN header, final verdict parsing, stderr/nonzero exit/timeout, identity and log preservation.
- [ ] Add explicit external tool selection and emit-only use while preserving existing default MFE command, output and resume behavior. Do not mix MFE and external results in the same resumable file.
- [ ] Exercise a REAL obtainable join checker on known positive/negative or inconclusive examples; if blocked, finish adapters/tests but mark local integration unfinished.

## Task 5: Representative checks, review, documentation
Files: relevant rewrite tests/docs; only files needed by this feature.
- [ ] Run small fixtures and bounded serial checks on impty/base, P4 $join_text and one small narrow/multiple-inheritance slice selected from actual sizes.
- [ ] Run relevant rewrite and CLI tests, targeted main build, changed-file formatting and MFE golden comparisons. Separate pre-existing failures.
- [ ] Review the complete diff against the proof obligations and scope; fix defects and rerun affected checks. Follow applicable review/verification skills; if an independent reviewer is used it must also be gpt-6-sol xhigh, no heavy parallel runs.
- [ ] Update todo.md/CORE_LOGIC.md for implemented behavior and exact limitations, not unmeasured success claims.
- [ ] Verify primary checkout hashes/status unchanged and no commits. Write concise Korean completion or partial/blocker report with all evidence and paths.

## 실행 결과와 남은 과제 (2026-11-25 KST)

- Task 1: impty/P4 기준선과 공식 ARI JOIN 문법 확인. 조건 추가 변수
  `a -> Y:A if c ↓ Y`의 폐쇄성 문제를 일반적으로 해결하지 못해, RHS나 다른
  조건에 쓰이는 추가 변수는 명시적으로 거부한다. 한 번만 쓰이는 독립 `s ↓ Y`
  중 원본에서 `Y=s`로 성립하는 경우만 지원한다.
- Task 2: MFE 정렬 복원을 `Sorted_view`로 공유했다. impty 골든은 바이트 동일,
  slice/full 규칙 변수 정렬 테스트 통과. `To_mfe`의 normalized-chain 서명
  처리는 기존 위치에 유지했다.
- Task 3: 직접 주입, 다중 상속 합성, 규칙 전체 변수 특수화와 확장 한도,
  ARI JOIN 내보내기 구현. `P4 $cast_string` 1규칙 슬라이스는 9,455줄로
  내보내졌고, `$join_text`는 현재 복원 서명 `Text`/`List` 부적합으로 거부됐다.
- Task 4: 입력·stdout·stderr·시간·종료 상태·실행 파일 해시 기록과 엄격한
  최종 판정 파서를 구현했다. 공개된 로컬 JOIN 배포본을 찾지 못해 실제
  도구 검증은 미완료다. 임의 실행기의 YES는 `UNVERIFIED-TOOL-YES`로만 기록하고
  실패 종료한다.
- Task 5: rewrite 전체 테스트와 impty MFE 골든·실제 작은 MFE 검사 통과.
  일반 조건 바인더 지원, 실제 JOIN 도구 통합, P4 대형 슬라이스 확장 비용은
  후속 과제다. 수학적 계약과 정확한 범위는
  `spectec/lib/rewrite/SORTED_CONFLUENCE.md`에 기록했다.

Ruling: 전체 복원 서명을 외부 ARI에 선언한다. 미사용 생성자를 없애 원래
가능한 치환을 누락하는 위험을 줄이지만, MFE의 서명 가지치기보다 파일과
주입 합성 규칙이 커진다. 실제 도구의 JOIN 능력이 검증되기 전까지 외부
판정을 증명으로 승격하지 않는다.

## 후속 실행 (2026-11-25 KST)

- 조건 바인더 지원을 전역 Val 인자 서명·Val 규칙 변수 범위로 확장했다.
  모든 선언을 검사하므로 미사용 좁은 연산자가 있으면 게이트가 닫힌다.
  RHS/후속 조건/생성자 패턴 바인더의 작은 JOIN 의미 검사를 추가했다.
- Maude kind 수준 `$join_text`는 단순 과적재 추가가 의미를 바꾸므로
  별도 kind-complete 인코딩 전까지 계속 거부한다. 작은 Maude 모듈에서
  오류 kind 항의 축약·sort 회복과 과적재 전후의 sort 차이를 재현했다.
- 공식 논문·홈페이지·저자 공개 코드 목록·ARIWeb·컨테이너 검색을
  조사했지만, 설치 가능한 로컬 JOIN 도구는 확보하지 못했다. 실제 도구
  YES 승격은 여전히 금지한다. 증거와 남은 의무는
  `spectec/lib/rewrite/SORTED_CONFLUENCE.md` 및 run 디렉터리의
  `resume-result.md`에 기록한다.

## 2026-11-28 KST 재개

- [x] 기존 작업 트리와 미커밋 구현 보존, rewrite 기준 테스트 통과.
- [x] MFE 조건 바인더 경고의 영향을 작은 반례와 3개 대조군으로 확정.
  실제 비합류 계의 가능한 p/q 임계쌍을 CRC가 unfeasible로 제거했다.
- [x] 사용자 승인으로 ‘기본 MFE 출력 유지’ 중 판정 수용 제약 수정:
  미바인딩 경고가 있으면 단일·배치 CRC/ChC를 ERROR로 기록한다.
  입력 모듈 및 조건의 JOIN 표현은 유지한다.
- [x] 실제 MFE 회귀 RED(수정 전 YES/YES) → GREEN(수정 후 ERROR/ERROR).
  같은 배치의 정상 YES와 미해결 MAYBE 유지, callback 동일성 확인.
- [x] 외부 injection 결과가 같은 비합류 증인을 보존하는 회귀 추가.
- [x] 원시 증거와 직렬 재현 스크립트를 저장소에 보존:
  `docs/research/2026-11-28-mfe-binder-soundness.md`.
- [ ] 실제 JOIN 지원 로컬 도구 통합: 여전히 미완료.
- [ ] 일반 좁은 조건 바인더·Maude kind 보존 번역: 여전히 미완료.

위 작업은 검사 결과의 잘못된 성공 기록을 차단한 것이며, 외부 합류성
측정 전체 완료를 뜻하지 않는다. 대형 스윕·기존 결과 표 갱신·커밋은 하지
않는다. 오류가 있는 기존 TSV를 resume하면 이전 YES가 그대로 남는다.

- [x] 최종 검토의 중요 지적 보완: 전체 계의 `List<Text` 변을 생략하는
  기존 MFE 슬라이스를 외부 exporter가 허용하지 않도록 차단.
  변 누락/기존 export 허용을 RED로 확인한 뒤 거부로 GREEN.
  MFE 출력은 유지하고 `Sorted_view.global_subsorts`를 별도로 보존한다.
  실제 IL 비합류 증인이 아니라 정렬 관계 불일치 재현임을 계약에 명시.

최종 확인(2026-11-28): `dune runtest --force spectec/test/rewrite
spectec/test/cli`, main.exe 빌드, 실제 MFE 단일·배치 6사례, impty 골든
바이트 비교, `git diff --check` 통과. 리뷰 중요 지적은 위 거부 검사로 수정했다.
후속 사소 항목은 실제 도구 버전 기록과 ARI fN→원래 심볼 대응표다.
이들은 실제 JOIN 도구 통합·NO 증인 해독 시 필요하며 지금은 결과를
UNVERIFIED-TOOL로 유지한다. 기본 체크아웃의 상태는 작업 시작과 동일하고,
모든 변경은 기존 feat/rewrite-sorted-confluence 트리에 미커밋으로 남긴다.

## 검사기 확보만 진행 — 2026-11-28 KST

사용자 지시로 바인더·kind 번역 구현은 후속 논의까지 보류한다.
공식 홈페이지, 저자 공개 저장소의 브랜치·태그·릴리스, 대회 제출 경로,
ARIWeb 및 공개 아카이브를 조사했지만 로컬 JOIN 배포본은 확보하지 못했다.
특히 2026 제출 지침은 운영진에게 아카이브를 전달하는 절차이며,
StarExec 직접 접근은 로그인 화면이다. 로컬 설치·실행 검증은 미완료다.
다음 입력은 CO3 v2.7 또는 CONFident의 정식 배포 링크/실행 묶음이다.
연락처와 요청 항목은 `docs/research/2026-11-28-join-checker-acquisition.md`에
정리했다. 외부 문의는 발송하지 않았다. 번역·TSV·판정 수용 코드는 그대로다.

## 웹 검사기 확보 정정 — 2026-11-28 22:26 KST

사용자가 웹 버전을 지적하여 ARIWeb을 실제 실행했다.
2025 CTRS CO3/CONFident에 합성 JOIN 예제 3개씩, 총 6개를 직렬 제출:
합류 YES/YES, JOIN 비합류 MAYBE/NO, MFE 추가 변수 반례 NO/NO.
웹 검사기를 통한 검증은 가능하며 로컬 배포본 미확보와 구분한다.
화면의 timeout 상한은 60초. 실제 사양 업로드·웹 CLI 통합은 하지 않았고,
기존 도구 판정 수용 정책 및 바인더·kind 번역은 바꾸지 않았다.
원시 증거: `docs/research/2026-11-28-ariweb-evidence/`.
