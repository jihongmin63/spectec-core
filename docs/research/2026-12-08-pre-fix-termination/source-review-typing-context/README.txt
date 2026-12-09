typing context / wellformed 역사 원문 사전 검토

대상 commit: 8b5bb4d5b965340b2e7b9b9ee3c749b2292ac586
source-map SHA-256: 57562f92932b21f190a69b005ecb1cba4bce8ed0c9cad462dc4fe04565136c77

5.00-flow, 5.01-static-env, 5.02.1-typing-context,
5.02.2-typing-table-context, 5.03-typing-wellformed에 선언된
81개 root를 모두 검토했다. 함수 72개와 관계 9개이며 같은 원문 선언을
공유하는 specialization 그룹은 없다. 선언 81개와 source_clauses
328개를 모두 실제 읽었다. 선언 위치에 머무르지 않고 각 clause의 파일과
행을 따랐으며, 해당 5개 파일의 전체 1,565행도 읽었다. 중복을 제외한
선언/clause 영역은 1,081행이다. 원문 def/rule 시작점 328개를 source-map
각 clause와 별도로 대조하여 누락이나 label 기반 병합이 없음을 확인했다.

이번 결과는 solver verdict를 참조하지 않은 사전 원문 검토다.
최종 noYES+MAYBE 전수 진단이나 종료성·합류성 증명 완료가 아니다.
새 유한 증인은 없으며 새 비종료·비합류 결함을 주장하지 않는다.
수동 후보 측도는 유한하고 타입이 맞는 원문 구조에 관한 관찰이다.
생성 unsorted TRS, 번역 guard, 범위 밖 helper의 검증을 대신하지 않는다.
일반 기능 문제로 범위를 넓히지 않았다.

주요 관찰

TC01: context 검색은 LOCAL→BLOCK→GLOBAL cursor 순위가 감소한다.
TC02: batch adders는 환경이 커져도 원래 입력 tail을 소모한다.
TC03: table priority의 수치는 증가하거나 DELTA=0일 수 있지만 재귀
      entry 목록은 감소한다. 여러 lpm key, 음수→nat 매칭 등은 부분성
      경계로 남기며 무한 실행으로 분류하지 않는다.
TC04: tableEntry_lpm_prefix'는 w>0에서 w−1로 진행한다. prefix 증가가
      이 감소를 무효화하지 않는다. LPM/LPM join 및 일부 prefix 패턴은
      성공 clause가 없는 경계다.
TC05: Type_wf, CallableTypeDef_wf, CallableType_wf, ParameterType_wf,
      ReturnType_wf의 상호호출은 원래 AST payload와 helper 단계로 본다.
      B 집합은 늘 수 있다. NAME은 membership만 검사하고 환경을 펼치지 않는다.
TC06: 24개 nestable/definable helper는 명시적 otherwise 없이 마지막
      wildcard를 둔다. 앞선 구체/재귀 패턴과 문법상 겹치므로 dispatch와
      생성 guard 및 유한 분기 증인을 확인할 후속 후보로 기록했다.
TC07: Type_wf의 non-default/default label은 SEQ와 RECORD에서 재사용된다.
      clause index·파일·행으로 구별해야 한다. ConstructorType_wf의 같은
      lhs는 unroll 결과 category 조건으로 분기한다.
TC08: join_flow의 otherwise, directionless_trailing'의 방향 guard,
      find_action'의 이름 불일치 guard도 분리 근거로 보존했다.

각 관찰의 정확한 원문·근거행·관련 root는 observations.json에 있다.
81개 선언 각각의 직접/상호호출, 후보 진행측도, 경계값, 겹침 및 후속
의무는 manual-notes.json과 declaration-review.tsv에서 확인할 수 있다.
24개 wildcard 후보의 각각의 최종 clause는 wildcard-candidates.json에 있다.

산출물

root-coverage.tsv/json: 전체 81개 root와 원문 선언의 연결.
clause-coverage.tsv: 328개 clause의 실제 파일·행·읽음 여부.
declarations.json / source-excerpts.txt: 선언과 모든 clause의 원문.
manual-notes.json / declaration-review.tsv: 81개 선언의 수동 검토 메모.
observations.json / wildcard-candidates.json: 주요 관찰 8개와 겹침 후보 24개.
call-edges.json: 문법상 호출 색인. 생성 helper와 의미론적 full graph는 아님.
coverage-summary.json: 범위·counts·source SHA·문법상 SCC·명시적 한계.
validation.json / artifact-hashes.json: 검증 결과와 산출물 해시.

읽기 전용 검증:
TZ=Asia/Seoul taskset -c 14,15,30,31 python3 -B \
  docs/research/2026-12-08-pre-fix-termination/source-review-typing-context/validate_review.py

build_review.py는 이미 작성한 수동 메모를 source-map과 연결하는 가벼운
생성기이다. 원문 읽기와 의미 검토를 자동화한 도구가 아니다. freeze 후
재생성하면 타임스탬프와 해시가 바뀌므로 읽기 전용 validator를 사용한다.
본 측정 파일·manifest·driver·기존 검토 기록은 변경하지 않았고 solver를
실행하지 않았다. 검토 도구는 CPU 14,15,30,31에서 실행했다. 시각은 KST다.
