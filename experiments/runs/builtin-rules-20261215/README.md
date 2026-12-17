# Builtin 규칙 보강 재측정 (`builtin-rules-20261215`)

- 번역기: `new-rewrite` `db6aa40c` (측정 당시 `d36f570f` 위 미커밋 작업 트리, 바이너리 sha256 `eefbd84522aa46c168b239dad7bed07bd7d7988e42731c33db169e131a06c534`)
- 명세: P4 명세 103개 파일(`spec_tree_sha256` `3e599321…`, `evaluation-2026-12-15`와 동일)
- 변경 영향: 868개 모집단 중 72개 정의(함수 29, 관계 43)의 인코딩된 분석 입력이 변경됨. 나머지 796개 정의는 입력 해시 동일로 기존 결과를 재사용하며, 766개 CRC 그룹 분할도 유지됨(`postpatch/impact-summary.json`).
- 종료성(`termination/`): 72 × 6 = 432/432 완료 (2026-12-15 15:55 – 2026-12-16 18:21 KST). 원 상태 합계 YES 96, MAYBE 80, TIMEOUT 238, RESOURCE_LIMIT 18.
- 합류성(`confluence/`): 40/40 대표 그룹(72개 정의) 완료 (2026-12-16 18:21 – 2026-12-16 20:51 KST). YES 10, MAYBE 5, TIMEOUT 25.
- 병합 스냅샷: `new-rewrite-paper`의 `paper/data/evaluation-2026-12-15-builtin-rules/` (종료성 715/868 YES, 합류성 309/868 YES).
- `prepatch/`·`postpatch/`의 원출력 디렉터리(`bin/`, `slices/`, `spec/`, `source/`)와 컴파일 산출물(`*.o`, `*.cmi`, `*.cmx`, `*.exe`)은 크기 때문에 서버 `/root/spectec-core/sweeps/builtin-rules-20261215/`에 둔다.
