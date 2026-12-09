# ARI JOIN 번역 연구 계획 · 다음 세션 인계

## 목표

`spectec.rewrite`의 원본 sort·바인더·kind·일반 JOIN 의미를 보존하는 **ARI JOIN CTRS 번역**을 찾는다.
기존 번역 구조의 변경을 최소화한다. 해결 방법은 다음 세션에서 연구하며 이 문서에서는 확정하지 않는다.

## 작업 문맥

- 작업트리: `/root/.codex/worktrees/fcd5/spectec-core`; 브랜치: `feat/rewrite-sorted-confluence`.
- 확인한 HEAD: `2b913d6c032afd066f09c42a76ef9a21396b4b58`. 먼저 이 작업트리의 `AGENTS.md`를 읽는다.
- 의미·반례: `docs/research/2026-11-28-guarded-confluence-soundness.md`.
- 이전 실험: `docs/research/binder-kind-ideas-experiments/README.md`, `docs/research/frozen-join-translation-experiments/README.md`.
- 도구·접속 근거: `docs/research/2026-11-29-confluence-tools-survey/README.md`.

## 현재 상태

- Sorted_view, injection exporter, ARI 직렬화와 진단 runner가 미커밋 상태다. 일반 좁은 바인더·kind-only RHS는 미해결이다.
- CO3·CONFident의 ARIWeb 실행은 검증했지만, CONFident 자체 웹은 폼만 확인했고 실제 실행은 아직 검증하지 않았다.
- 이번 연구의 미완료 실행은 없다. 다른 작업의 AProVE가 실행 중이므로 상태를 재확인하고 건드리지 않는다.

## 확정한 방향

- 실행 환경은 **CONFident 자체 웹**: http://zenon.dsic.upv.es/confident/ . 로컬 배포본 확보는 선행 조건이 아니다.
- 목표 산출물은 `(format CTRS join)`인 ARI 입력이다. 자체 웹이 요구하는 COPS JOIN 입력은 같은 규칙·변수·조건의 문법 변환으로 준비하고 두 파일을 함께 보존한다.
- 자체 웹은 기본 120초·최대 300초로 표시되어 있었다. 실제 사용 전 형식·제한을 재확인한다.
- 기존 전역 membership 가드 계획은 반례로 실패했다. `a→b, a→c, b→c if b↓x:A`에서 `a,b:Val; c:A<Val`인 split-witness 반례를 다시 성공안으로 제안하지 않는다.

## 다음 세션 작업

1. [ ] 원본 정적 sort 매칭·kind 축약·JOIN 의미와 위 실패 기록을 먼저 확인한다.
2. [ ] CONFident 자체 웹에 작은 합류·비합류 JOIN 대조를 제출하여 입력 수용과 판정을 검증한다. ARI↔COPS에서 조건 의미가 유지되는지도 확인한다.
3. [ ] 번역 후보를 연구용 규칙·합성 입력으로 구체화하고 작은 예제로 실험한다. 추상적인 후보 목록만 제시하며 선택을 요구하지 않는다.
4. [ ] split-witness, 좁은 바인더의 후속 JOIN/RHS, 반복 변수, 보조 기호 치환, `p(z:B)→z`의 잘못된 대입 차단을 검사한다.
5. [ ] cat/cons의 kind 회복·실패와 바깥/안쪽 분기를 검사한다. ground와 비ground를 구분하고 열린 `p(Z:B)→Z` 단계도 확인한다.
6. [ ] 실행은 직렬로 120초부터 진행하고 TIMEOUT일 때만 같은 입력을 300초로 재시도한다. 입력·원시 응답·도구 라벨·예산·KST 시간을 보존한다.

## 완료 기준

실제 입력 수용과 작은 양성·음성 대조의 기대 결과를 확인한 후보만 보고한다. 원본 단계 모의뿐 아니라 타깃의 새 JOIN이 원본 비합류를 숨기지 않는지도 검토한다.
보고는 “아이디어 → 작은 원본 → ARI 규칙과 웹 제출 입력 → 실측 → 남은 증명 의무”로 작성한다. 일반 건전성 증명과 작은 사례 성공을 구분하고, 성공 후보가 없으면 없다고 적는다.

## 제약과 중단 지점

연구용 스크립트·합성 입력·증거 작성만 허용한다. 자체 검사기 대체, 검사기 수정, JOIN의 matching/oriented 대체, innermost 강제는 제외한다.
MFE 미바인딩 조건 ERROR 차단과 UNVERIFIED-TOOL 정책을 유지한다. MAYBE/TIMEOUT/Unknown·자체 시뮬레이터 통과를 성공으로 간주하지 않는다.
기존 미커밋 변경·기존 TSV·기본 체크아웃 `/root/spectec-core`를 보존한다. 새 작업트리, 커밋·push·merge, 실제 사양 외부 전송, 대형 스윕, 웹 CLI 통합, 로컬 배포 검색 재시작은 하지 않는다.
검증 결과를 보고한 뒤 제품 구현 지시를 기다린다. 이 계획 자체는 제품 구현 승인이 아니다.
