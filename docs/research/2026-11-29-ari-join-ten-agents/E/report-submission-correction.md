# E 제출 입력 구문 감사에 따른 추가 기록

2026-11-29 KST. `report.md`의 독립 논증을 바꾸지 않는 입력 구문 정정이다.
최초 `zipper-{negative,positive}`의 ARI에 hole 선언이 있었지만 hole이 규칙에
나타나지 않아 COPS의 추론 서명에는 없었다. 최초 파일은 보존하며 제출하지 않는다.

**최종 제출 파일은 `zipper-v2-{negative,positive}.{ari,cops}`다.**
음성 13/양성 14규칙이다. 둘 다 기존 문맥 일반 규칙의 정확한 ground 인스턴스
`at(hole,qg(qa))->at(hole,qb)` 하나를 덧붙였다. 따라서 축약 관계와 모든 증인·복호화
논증은 같다. 양성/음성 사이의 유일한 차이는 여전히 `at(C,qp)->at(C,qq)` 하나다.
이 중복 인스턴스는 hole을 실제 규칙에 등장시켜 ARI 선언/COPS 추론 서명을 맞춘다.

`syntax-validation.json`은 기존 probe.py의 ARI 파서/구문 변환기를 재사용한
구문·arity 감사다. 자체 의미 checker가 아니며 외부 도구 실행도 아니다.
최초 입력에서의 실패를 숨기거나 이전 실측과 합치지 않았다. 모든 E 입력은
이 기록 시점에 외부 미실행이며, 웹 실행은 부모만 수행한다.
