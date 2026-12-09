# H 입력 규칙 순서 정정

2026-11-29 KST. 원래 독립 보고와 첫 입력들은 보존한다.

부모의 공통 `syntax_audit.verify`가 최초 `tensor-split-positive.ari`와 `.cops`의
규칙 AST **순서** 차이를 발견했다. ARI는 추가한 무조건 `b→c`를 마지막에 두었고
COPS는 첫 번째에 두었다. 규칙·변수·조건 자체와 축약 관계에는 차이가 없지만,
정확한 제출물 대응 규약에 어긋났다. 수작업 대조에서 이 순서 차이를 놓쳤다.

최종 제출용은 `tensor-split-v2-{negative,positive}.{ari,cops}`다.
기존 ARI 규칙 순서를 그대로 두고 기존 `probe.py:convert`를 재사용하여 COPS를 만들었다.
공통 `syntax_audit.verify`로 두 v2 쌍의 규칙 AST·arity·변수 동일성을 확인했다.
양성/음성 차이는 여전히 마지막 무조건 `b→c` 한 규칙이다.
`syntax-validation-v2.json`에 감사 결과와 해시를 보존했다.

이 반례 쌍은 성공 번역 제안이 아니라 product JOIN 수선안의 음성 계약 검사이며,
음성 원본 NO/타깃 YES, 양성 원본 YES/타깃 YES 예상은 그대로다. 외부 제출·실행은 하지 않았다.
