# Proof TRS 실행 및 IL diff 구현 계획

> 실행: superpowers:executing-plans와 test-driven-development를 적용한다. 사용자 지시에 따라 재승인·커밋 없이 이 세션에서 구현한다.

Goal: termination의 무정렬 무조건 TRS를 그대로 분기 탐색하고 동일 명세 IL interpreter 결과와 비교한다.
Architecture: Analysis compile → dependency slice → Termination.prepare.input.rules → OCaml BFS. 모든 위치/규칙을 열거하고 원래 term 구조로 방문 중복만 제거한다. 값 decode/canonicalize는 관측 결과 비교에만 쓴다.
Tech stack: OCaml, Dune, 기존 P4_frontend/To_maude/Of_maude, corpus용 Python 표준 라이브러리.
Spec: 2026-11-29 사용자 작업 지시(본 계획에 구현 계약을 보존).

제약: 기준 1e73f5bf, feat/rewrite-trs-run, 원본 변경·측정 프로세스 접근은 읽기만. KST. proof 규칙·명세 의미 변경 금지. 무거운 실험 겹치지 않기. 커밋/merge 금지.

검토 초점: 조건 실패 옆 성공, 여러 결과, 반복 변수와 arity, 사이클/한도/일치 후 미완료, gensym과 출력 tuple/zero-output, interpreter/decode 오류 구분, trace 변조/재생.

## Task 1: 분기 탐색 엔진

파일: lib/rewrite/trs_run.ml/.mli, rewrite.ml/.mli, test/rewrite/test_trs_run.ml, dune.
인터페이스: prepare(rule pairs) → indexed runner; steps / replay; search ~timeout ~max_states ~start → normal forms + trace + completion + counts.
- [x] 작은 hand-written TRS 테스트 작성, 실패 확인.
- [x] 반복 변수의 구조적 일치, (name, arity) 색인, 치환/모든 위치 rewriting 구현.
- [x] BFS, 원래 term visited, 상태/시간 한도, parent trace 및 검증 재생 구현.
- [x] 실패 분기/성공 분기 공존, 2개 정상형, root/non-root 선택, 순환, 제한 테스트 통과.

## Task 2: 값과 CLI 연결

파일: trs_run.ml/.mli, maude/of_maude.ml/.mli, cli/rewrite/run_command.ml, 필요 시 trs_command.ml/.mli, test/rewrite/test_trs_pipeline.ml, test/cli/rewrite-trs.t.
인터페이스: structural start_app, Of_maude.values_of_term (문자열 왕복 없이 기존 decoder 공유), Termination.prepare와 동일 규칙을 받는 CLI.
- [x] 작은 실제 명세 fixture와 interpreter 비교/다출력/seed 테스트 작성, 실패 확인.
- [x] --trs, --max-states, --timeout, --trace-dir 연결. raw --start는 TRS ground 문법, --p4는 기존 frontend.
- [x] 탐색 완료와 제한 중단, MATCH_FOUND와 DIFFERENT_FOUND, stuck/decode/interp 오류를 독립 기록.
- [x] 종료 0: 완료 + 정상 결과 + (비교 시 일치 존재/다른 결과 없음/오류 없음). 종료 1: 차이/오류/결과 없음. 종료 3: 그 외 미완료. 종료 2: 사용법. 배치 우선순위 오류 1 > 미완료 3 > 성공 0.
- [x] trace에 정확한 규칙/시작항/규칙 번호/위치/종료항 보존. replay 검증 테스트. native/structural 회귀 확인.

## Task 3: corpus와 검증/문서

파일: check_diff_trs_p4.py, 해당 스크립트 테스트, todo.md, CORE_LOGIC.md.
- [x] 직렬 corpus 실행·집계. 전용 결과 디렉터리, 설정/명령/로그/TSV. 기존 결과 덮어쓰기와 암묵적 resume 금지.
- [x] 작은 TRS → 작은 명세 → 최소 P4 → 소규모 corpus 순으로 실측. 실행 중인 종료성 측정 때문에 짧고 낮은 한도만 사용.
- [x] build spectec/bin/main.exe, rewrite/CLI 테스트, 변경 파일 포맷, impty golden 확인.
- [x] 독립 최종 코드 리뷰와 실제 관측 결과/제한/명령 문서화. 전체 corpus는 소규모 비용으로 판단.

## 진행 기록 (KST)

- 2026-11-29 14:33: 별도 worktree 생성, AGENTS.md 전달. AProVE Expr_ok 측정 실행 중 확인. 원본 수정 없음.
- 현재 소스의 Dune 루트는 저장소 루트이다. 중첩 worktree에서는 --root .와 spectec/... 타겟을 명시한다(AGENTS.md의 옛 명령 대신).

- 2026-11-29 14:59 KST: Task 1 complete. 미구현 API RED 후 매칭·arity·BFS·trace·cycle·limits 테스트 GREEN.
- Task 2 complete. 실제 IL Pair 다중 출력 비교, zero-output, gensym seed/nested tuple 검증. proof slice의 cat 누락은 증인으로 보존. CLI 실행/제한/입력 오류/trace 및 결과 분류 테스트 통과.
- Task 3 complete. 새 corpus 드라이버 Python 5개 테스트 통과. 생성 P4 3개와 실제 corpus 3개를 별도 출력에 측정. 전자는 모두 STATE_LIMIT(일치 1), 후자는 60초 PROCESS_TIMEOUT(입력별 관측 없음). 전체 corpus는 비용과 진행 중 측정을 고려해 생략.
- 최종 검증: `dune runtest --root . -j 1 --force spectec/test/rewrite spectec/test/cli` exit 0 (OCaml 7개 테스트 실행기, Python 5개, CLI suite). `dune build --root . -j 1 spectec/bin/main.exe @spectec/lib/rewrite/fmt @spectec/lib/cli/rewrite/fmt @spectec/test/rewrite/fmt` exit 0. impty CTRS golden byte 일치, git diff --check 통과.
- 실제 Maude 작은 명세: native MATCH / structural MATCH. 실제 빈 P4 witness: CLI 재생 6 steps, exit 0, wall 6.938초.
- Final review: 독립 읽기 전용 리뷰 완료, Critical/Important 없음.
- Final: minor (deferred): 사용자 지정 spec-dir의 파일 자연 정렬이 기존 수집기의 컴포넌트/leading-zero 규칙과 완전히 같지 않다. 기본 P4 경로는 사용했고, interpreter/번역에는 같은 순서가 전달된다.
- Final: minor (deferred): batch 전체 stdout을 끝에 출력하므로 process timeout이면 앞 입력의 완료 관측도 잃을 수 있다. PROCESS_TIMEOUT으로 보존하며 성공으로 집계하지 않는다. chunk 1로 손실 범위를 제한할 수 있다.
- Ruling: proof TRS 의미 보존성 및 최소 gensym cat 누락은 실행기가 관측할 대상이므로 수정하지 않는다 — 사용자 제약이며, 완료/일치 보장은 범위 밖이다.
- Ruling: 전체 corpus 성능·완전 탐색은 낮은 한도 측정 이상으로 추론하지 않는다 — 기존 측정과 분기 증가를 고려했다. 큰 입력의 결과와 비용은 미확인으로 남는다.
- Ruling: 리뷰어가 실행하지 않은 빌드/테스트와 문서는 주 실행자의 실제 검증/기록으로 보완했다 — 독립 리뷰는 소스 검토 범위에 한정된다.
- 원본 문서의 별도 AL 관련 변경을 관측했으나 가져오거나 되돌리지 않았다. 원본의 기존 paper/sweeps/.gitignore·측정 프로세스/산출물은 건드리지 않았다.
- 커밋·stage·merge·push 없음. HEAD는 기준 1e73f5bf, 브랜치 feat/rewrite-trs-run, worktree 보존.
