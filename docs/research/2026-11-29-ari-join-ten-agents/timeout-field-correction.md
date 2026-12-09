# TIMEOUT 필드 해석 정정

첫 두 요청에서 사용한 transport의 explicit_timeout regex는 응답 본문 전체에서 Timeout 줄을 검색했다. 서비스의 예산 표시/하위 처리 출력과 최상위 최종 판정을 혼동할 수 있으므로 최상위 TIMEOUT일 때만 참이 되도록 수정했다. 입력·요청·원시 응답·기존 result.json은 보존한다. 감사에서는 최상위 verdict로 다시 계산하고 원래 필드와 구분한다. 01-control-positive의 최종 판정은 YES이며 TIMEOUT 재시도 대상이 아니다. 02-control-negative도 시작 시 구버전을 읽었으므로 같은 재감사 대상이다. 이 필드 오류로 재시도한 요청은 없다.
