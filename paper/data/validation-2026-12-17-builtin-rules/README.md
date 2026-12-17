# 실행 일치: 인터프리터 대 실행용 CTRS (builtin 규칙 추가 후 빌드, P4 코퍼스 전체)

- 시작: 2026-12-17T09:35:30+09:00 (KST) · 종료: 2026-12-17T10:09:12+09:00 (33분 42초, exit 0). 다른 측정과 겹치지 않게 실행했다.
- 서버: d8af7f18d0ae (Docker 컨테이너) · AMD Ryzen 9 9950X 16-Core Processor · 논리 코어 32 · MemTotal 127011480 kB · Linux 6.17.0-41-generic
- 바이너리: sha256 `eefbd84522aa46c168b239dad7bed07bd7d7988e42731c33db169e131a06c534`. `sweeps/builtin-rules-20261215`의 종료성·합류성 측정에 쓴 것과 같은 파일이다.
- 소스: `d36f570f` 위의 커밋하지 않은 builtin 변경. 소스 524개의 해시는 `paper/evidence/2026-12-15-builtin-rule-contract-review/integration/verification.json`에 있으며, 실행 직전에 작업 트리와 모두 일치함을 확인했다.
- 하네스: `eval/validation/check_diff_p4.sh`, 기본 설정(ITIMEOUT 300, BATCH_TIMEOUT 1800, CHUNK 30, RESCHUNK 20). 실행 스크립트는 scripts/run_validation.sh, launcher는 scripts/launcher.sh(실행 때 이름은 bin/spectecx).
- 명세: `spectec/specs/p4`, spec_tree_sha256 `3e599321…`. 논문 metadata의 종료성·합류성 명세와 같다. 명세와 코퍼스는 69145b19와 차이가 없다.
- Maude 3.5.1 (sha256 `9dd4044e…`)

## 결과 (summary.json)

| 구분 | 검사 | 일치 | 비고 |
|---|---|---|---|
| 인터프리터 통과(값 비교) | 1239 | **1239** (MATCH) | MISMATCH 0, Maude STUCK/TIMEOUT/ERROR 0 |
| 통상 거부 | 297 | **297** (Maude STUCK) | Maude OK(불일치) 0, TIMEOUT 0, ERROR 0 |
| 인터프리터 미해결 | 32 | – | TIMEOUT 2, PARSE_ERROR 29, ERROR 1. 거부로 세지 않음 |

2026-12-10 실행(`../remeasure-69145b19/validation`)과 프로그램별로 대조했고, 1,568개 모두 인터프리터 상태·Maude 상태·값 비교 결과가 같다(실행 시간은 제외).
따라서 미해결 프로그램도 그 README에 적힌 것과 같다. `p4_16_errors/issue1944.p4`는 이번에도 인터프리터 TIMEOUT, Maude OK다.

## 주의
- 코퍼스는 인터프리터의 `p4 typecheck`만 실행한다. 새 builtin 규칙이 이 프로그램들에서 실제로 쓰이는지는 따로 세지 않았다.
- 하네스가 프로그램별 원출력을 지우므로 보관 대상은 위 표와 로그뿐이다. 원본 실행 디렉터리: `sweeps/validation-builtin-rules-20261217/`(Git 제외).
