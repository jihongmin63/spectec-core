table/control typing 역사 원문 사전 검토

대상 commit: 8b5bb4d5b965340b2e7b9b9ee3c749b2292ac586
source-map SHA-256: 57562f92932b21f190a69b005ecb1cba4bce8ed0c9cad462dc4fe04565136c77

선별 기준은 선언 경로가 아니라 실제 source_clauses 위치이다.
5.14.1-typing-control-table.spectec 또는
5.14.2-typing-control-declaration.spectec에 clause가 있는 모든 root를
선택했다. 결과는 31개 root = 31개 원문 선언, 모든 clause 115개다.
함수 11개와 관계 20개이며 specialization 공유 그룹은 없다.
17개 관계 선언은 5.04-typing-relation.spectec에 있어 해당 선언도 읽었다.
선택된 모든 root의 모든 clause가 두 대상 파일 안에 있으므로 이번 선택에
대해 범위 밖 미독 clause는 없다. 두 구현 파일 전체 1,153행과 각각의
선언을 실제 읽었다. 선언/clause의 중복 제외 원문 영역은 931행이다.
사용한 원문 파일은 선언 파일 포함 3개이며 5.04 전체를 읽었다는 주장은 아니다.

이번 결과는 solver verdict를 참조하지 않은 사전 원문 검토다.
최종 noYES+MAYBE 전수 진단이나 종료성·합류성 증명 완료가 아니다.
새 유한 증인은 없고 새 비종료·비합류 결함을 주장하지 않는다.
원문 finite AST/목록에 대한 국소 후보 진행측도는 unsorted 생성 TRS의
종료성 인증서가 아니다. 외부 helper와 관계로 나가는 호출은 별도 의무다.
일반 기능 문제로 검토 범위를 넓히지 않았다.

주요 관찰

TB01: compat_table_exact_optional_key L8–15 및
      compat_table_lpm_ternary_range_key L18–24의 최종 wildcard에
      otherwise가 없다. 구체/재귀 패턴과의 문법상 겹침 후보 2개이며
      dispatch/생성 guard·유한 증인 확인 전 비합류로 확정하지 않는다.
TB02: name_expression은 원래 AST 자식으로 재귀한다. TableKey_ok
      L99–100의 strip_all_whitespace/name_annotation_default 경로는
      별도 외부 의무이며 이름의 AST 측도만으로 보증하지 않는다.
TB03: split_dataplane_parameters의 방향 guard는 분리되고 tail이 감소한다.
      Call_convention_ok와 subexpression helper는 외부 의무다.
TB04: keys/actions/properties/control declarations 및 keyset pair 목록은
      tail로 진행한다. context/state 크기 증가와 입력 감소를 구분했다.
TB05: keyset의 mode·singleton guard와 반복된 rule label을 읽고 각각
      보존했다. generic expression과 특정 syntax의 실제 비겹침은
      AST category/생성 guard 대조가 필요하다.
TB06: NoAction 삽입은 ACTIONS에 도달하면 반환하고 그 전에는 tail을
      소모한다. 삽입한 action/default property를 자기 재귀 입력으로
      다시 넣는 원문 호출은 없다.
TB07: entries 처리 L802–817은 SIZE를 실제 entry 길이로 설정하고,
      priority_delta L856–878은 >0을 요구한다. 임의 low-level
      context의 숫자 경계를 이 호출자의 도달 가능한 결함으로 옮기지 않는다.
TB08: Expr_ok/Expr_eval_lctk 및 외부 선언 typing의 전체 진행은 별도
      검토 대상이다. 선택된 root 내부에 비자명한 SCC가 없다는 사실을
      범위 밖까지 포함한 전체 호출 그래프에 일반화하지 않는다.

모든 관찰은 observations.json의 실제 clause 파일·근거행·원문·root에
연결했다. 31개 선언별 상세 메모는 manual-notes.json과
 declaration-review.tsv에 있다. wildcard-candidates.json에는 두 후보의
정확한 최종 clause를 보존했다.

산출물

root-coverage.tsv/json: 31개 root를 원문 선언과 연결.
clause-coverage.tsv: 115개 clause의 실제 위치·읽음 여부.
declarations.json / source-excerpts.txt: 선언과 모든 clause 원문.
manual-notes.json / declaration-review.tsv: 직접재귀·상호호출·측도·경계·겹침.
observations.json / wildcard-candidates.json: 주요 관찰 8개와 후보 2개.
call-edges.json: 문법상 호출 색인; 전체 의미론적 호출 그래프가 아님.
coverage-summary.json: 정확한 범위·원문 SHA·문법상 SCC 및 한계.
validation.json / artifact-hashes.json: 검증 결과와 산출물 해시.

읽기 전용 검증:
TZ=Asia/Seoul taskset -c 14,15,30,31 python3 -B \
  docs/research/2026-12-08-pre-fix-termination/source-review-typing-table/validate_review.py

build_review.py는 작성된 수동 메모를 source-map과 연결하는 도구이다.
원문 읽기와 의미 검토를 대신하지 않는다. freeze 후에는 타임스탬프와
해시가 바뀌는 재생성 대신 읽기 전용 validator를 사용한다.
기존 실험 파일·manifest·driver·기존 검토 기록은 변경하지 않았다.
solver는 실행하지 않았으며 검토 도구는 CPU 14,15,30,31에 제한했다.
시각은 KST다.
