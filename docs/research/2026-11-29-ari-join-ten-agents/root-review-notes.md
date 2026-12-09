# 주 세션 검토 노트

2026-11-29 KST. 외부 판정과 수학적 논증을 구분한다.

## A 초기 검토

모든 타깃 RHS root가 tt/run이고 유효 코드·ID 문법에 이들이 없으면, 유효 데이터로 끝나는 마지막 rewrite는 존재할 수 없다. 따라서 임의 혼합 항이 유효 데이터로 회복될 수 없다는 역방향 고정성이 성립한다. all-variable static guards와 context sibling kind guards를 빠짐없이 둔 정확한 relational 스키마에서는 유한 조건 증명 트리 크기에 대한 상호 귀납으로 step endpoint 순수성과 run JOIN 복호화를 연결할 수 있다.

전체 타깃 합류의 추가 핵심은 현재 두 redex가 겹치지 않는다는 사실만이 아니라, tt 또는 run(pure)로 줄어든 자식이 부모의 유효 데이터 검사를 새로 만족시킬 수 없다는 점이다. 임의 혼합항의 바깥 skeleton은 고정되고 유한한 활성 run/query 위치별로 합류를 구성한다. D와 후속 적대적 reviewer가 이 부분을 검토한다. 단일 kind·고유 선언·전체 서명·속성 없음이라는 정확한 지원 범위를 유지한다. 다중 kind/과적재 지원 또는 기존 exporter 정당성을 자동 주장하지 않는다.

## B 초기 검토

유한 step/reach/JOIN 증거는 코드와 별도의 inert constructor이며 모든 필드가 더 작은 증거/정적 검사에서 확인되는지 필요하다. 실제 16-rule split 파일은 일반 명시적 typing-proof 스키마의 간소화된 상수 서명 사례다. 이 파일의 양성은 원본 binder sort A→Val 한 변경이다. 좁은 입력에서 b→c의 유한 proof는 자기보다 작은 동일 의무를 요구하므로 성립하지 않는다. 넓은 입력은 x=b와 reflexive 양 경로로 즉시 유한 proof가 있다. E가 별도 검토한다.

## C 초기 검토

정확한 profile 집합 동등과 단순 기존 sort 보존을 구분하도록 요청했고 최종 C 보고에 구분되었다. extra-variable 없음은 각 target 치환이 순수 LHS 하위항에서만 유래하게 하는 데 필수다. 모든 인자 profile을 연산자 이름에 기록해야 변수의 선언 sort 역추론이 가능하다. 재귀 바인더 tail을 무정렬로 열어 두는 반례는 all rules profile 동등에서도 성립하며 C의 제한 정리를 일반화할 수 없음을 보여준다. F가 열린 변수 및 matching inversion을 검토한다.

## 실행 정책

새 구문 감사는 ARI/COPS AST·변수·arity만 비교한다. 의미 탐색기·합류성 검사기 대체는 없다. 웹 결과는 response 첫 최상위 판정만 읽는다. MAYBE 5바이트만 있으면 입력 수용/증명 내부도 확인되지 않은 것으로 남긴다. 기존 raw/result는 덮어쓰지 않는다.
