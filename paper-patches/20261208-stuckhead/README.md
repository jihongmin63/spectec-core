# 논문 3.3장 별도 패치

2026-12-08 KST. 최신 `/root/spectec-core/paper/sections/pipeline.tex`와 4.2장
`validation.tex`를 기준으로 범위를 확인했다. 공유 논문에는 적용하지 않았다.

`pipeline-3.3.patch`는 다음 두 파일만 변경한다.

- `paper/sections/pipeline.tex`: 합류성 전용 constructor-head guard 보충,
  base CRC와 sorted 증인의 동일 계약, 정규화 별도 범위, 성공/거부 및 증명 한계.
- `paper/figures/translation-row-b.tex`: 공통 Analysis에서 합류성 보충과
  종료성 raw export가 갈라지는 경로.

`before/`와 `baseline.json`은 편집 당시 원문/해시이며 `after/`는 제안본이다.
`translation-row-b-preview.pdf`는 독립 렌더 미리보기(식 번호는 3.3 대체 표기)다.
공유 작업 트리에서 `git apply --check`가 통과했고, 논문 사본에서 pdflatex 두 번과
도식 렌더가 통과했다. 전체 사본 빌드에는 기존 미해결 인용 경고가 있다.
3.3장의 결과 해석은 guard 보충만으로 join/raw 의미 보존이나 전체 거부를 증명하지
않음을 명시한다. 수치와 재현 자료는 이 작업 트리의
`spectec/lib/rewrite/CONFLUENCE_STUCKHEAD.md`에 있다.

적용 전 확인이 필요하다는 사용자 지시에 따라 이 패치만 제공한다. 다른 브랜치
병합, 공유 논문 변경, 4.2장 결과 교체 및 커밋은 수행하지 않았다.
