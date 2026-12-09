목표
spectec.rewrite의 바인더·kind 문제를 전역 타입 조건 방식으로 해결하기 위한 의미 보존 검토를 이어가세요.
먼저 합류성 YES 전이의 논증과 반례 검토를 끝내고, 지원 범위 및 구체 구현안을 보고하세요.

문맥
작업트리: /root/.codex/worktrees/fcd5/spectec-core
브랜치: feat/rewrite-sorted-confluence / 인계 시 HEAD: 2b913d6c032afd066f09c42a76ef9a21396b4b58
이 작업트리의 AGENTS.md를 읽고 기존 미커밋 변경을 보존하세요. 새 작업트리를 만들지 마세요.
계획: docs/superpowers/plans/2026-11-28-guarded-confluence.md
설계: docs/superpowers/specs/2026-11-28-guarded-confluence-design.md
기존 계약: spectec/lib/rewrite/SORTED_CONFLUENCE.md — injection 방식의 계약이며 새 방식의 증명이 아닙니다.

상태
Sorted_view, injection exporter, ARI JOIN 직렬화, 로컬 진단 runner는 미커밋 구현되어 있습니다.
MFE의 미바인딩 경고가 거짓 YES를 만드는 반례를 확보했고, 단일·배치 결과를 ERROR로 막았습니다.
전역 타입 조건 번역은 아직 구현하지 않았고, 일반적인 건전성도 증명하지 않았습니다.
로컬 배포본은 없지만 ARIWeb의 2025 CTRS CO3·CONFident 실제 실행은 확인했습니다.
합성 3종 결과: 합류 YES/YES, JOIN 비합류 MAYBE/NO, MFE 추가 변수 반례 NO/NO.
증거: docs/research/2026-11-28-ariweb-evidence/ 및 docs/research/2026-11-28-mfe-binder-soundness.md.
rewrite·CLI 테스트, main 빌드, 실제 MFE 6사례, impty 골든은 이전 검증에서 통과했습니다. 새 변경 후 재검증하세요.
인계 세션의 미완료 검사 작업은 없습니다. git 상태·프로세스·웹 가용성은 의존 전에 재확인하세요.

합의한 방향
모든 원본 규칙 변수의 타입을 is_S(x) ↓ tt 조건으로 옮깁니다. 조건에서 생긴 변수만 검사하지 않습니다.
요구 타입은 고정합니다. 타입 판정 인자 안의 계산과 kind 중간항을 허용하되 평가 순서를 강제하지 않습니다.
전체 서명에서 연산자 membership 및 subsort 규칙을 생성하고 원래 JOIN과 변수 동일성을 유지합니다.
보조 기호를 원본 값으로 무조건 인정하지 않습니다. 특히 is_Val(x) → tt를 정당화 없이 넣지 않습니다.
원본 타입 선언 변경, JOIN을 matching/oriented로 교체, innermost 강제는 채택하지 않습니다.

작업
1. 계획 Task 1–2부터 진행하고 원본 sort 매칭/kind 축약과 타깃 조건 유도의 의미를 명시하세요.
2. Confluent(T(R)) ⇒ Confluent(R)를 검토하고 추가 전제가 필요하면 검사 가능한 조건으로 적으세요.
3. 좁은 바인더의 후속 사용, 반복 변수, 서로 다른 축약 경로, 보조 기호 치환의 반례를 찾으세요.
4. p(z:B)→z의 전역 가드, cat/cons의 kind 회복·회복 실패, 바깥/안쪽 두 분기를 작은 사례로 확인하세요.
5. 필요하면 작은 합성 사례만 ARIWeb에 직렬 제출하고 원시 입력·응답·시간을 보존하세요. 로컬 배포 검색을 재시작하지 마세요.
6. 검토 결과와 구현안을 보고한 뒤 구현 지시를 받으면 계획 Task 3–5를 수행하세요.

완료 기준
증명된 사실, 실측, 미해결 주장을 구분한 검토 결과와 지원 범위가 있어야 합니다.
구현 시 기존 MFE·injection 경로를 보존하고 새 회귀, rewrite·CLI 검사, impty 골든을 통과해야 합니다.
작은 예제 성공이나 웹 YES만으로 일반 번역의 건전성 또는 원본 P4 합류성을 주장하지 마세요.

제약
기본 체크아웃 /root/spectec-core, 다른 작업, 기존 결과 TSV는 수정하지 말고 커밋·push·merge하지 마세요.
실제 사양 외부 전송·대형 스윕·웹 CLI 통합은 이번 검토 범위에 포함하지 않습니다.
기존 미바인딩 ERROR 차단과 UNVERIFIED-TOOL 수용 정책은 유지하세요.

보고 후 기다릴 지점
새 방식이 의미를 바꾸거나 반례가 나오면 원인과 대안을 보고하고 방향 변경 전에 기다리세요.
Task 1–2의 지원 계약 및 구현안을 제시한 뒤, 제품 코드 구현 지시를 기다리세요.
