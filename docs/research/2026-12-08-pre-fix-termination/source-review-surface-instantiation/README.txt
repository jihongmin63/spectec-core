surface / dynamic-runtime / instantiation 사전 수동 source review

범위와 읽기 완료
역사 commit 8b5bb4d5b965340b2e7b9b9ee3c749b2292ac586 및 고정 source-map.json을 사용했다.
선언 경로 기준 1-p4-surface/* 37개, 6-dynamic-runtime/* 13개,
7-instantiation/* 74개를 골라 정확히 124 root(85 function, 39 relation)를 검토했다.
124 원문 선언과 source-map의 실제 source_clause 358개를 모두 직접 읽었다.
35 root의 153개 clause가 선언 파일과 다른 파일에 있었다. 7.03-inst-relation.spectec의
선언 위치만 보고 끝내지 않고 각 실제 rule 파일을 읽었다. 관련 원문 파일은 21개이다.
$init_objectState는 선언만 있고 clause 0개, empty=true인 상태를 그대로 기록했다.

review.txt의 SI-001..SI-124는 각 root의 진행·호출 의존성, 겹침·경계,
기존 두 종료성 메커니즘과의 연결, 별도 기능 메모를 담는다.
coverage.tsv에는 원래 symbol과 source-map의 정확한 선언 좌표 key 및 모든 clause 위치가 있다.
clauses.tsv는 358 clause 각각의 실제 파일·행·열·rule label·source_clause_index·SHA를 담는다.
source-excerpts.txt는 사람이 읽은 선언과 모든 절의 원문 행을 보존한다.

핵심 관찰과 한계
- Surface flattening은 입력 parse tree의 엄격한 하위 구조를 따라 재귀한다. 결과 목록의
  크기가 증가할 수 있으므로 결과 길이를 감소 척도로 삼지 않았다. 정의별 구체 근거는
  review.txt에 기록했다. 이는 전체 의존 closure의 기계적 종료성 증명은 아니다.
- Dynamic-runtime helper는 주로 constructor별 projection/dispatch이다. declaration-only
  init_objectState hook의 부재를 비종료 결함으로 세지 않았다.
- instantiation의 목록 규칙은 head 처리 후 tail로 진행한다. LOCAL/BLOCK/GLOBAL lookup은
  scope cursor를 순서대로 바꾼다. Expr/Stmt의 많은 규칙은 하위 syntax를 instantiate한다.
  FOR는 이 단계에서 body를 한 번 instantiate하며, parser transition graph도 여기서 실행하지 않는다.
- Constructor_call -> local declarations -> InstDecl_inst -> Constructor_call은 환경에서
  constructor definition을 다시 가져오는 경로를 포함한다. 전체 strict-subterm 감소나
  전역 ranking은 이번 읽기로 확립하지 않았다. 원 P4 typecheck/caller 제약을 확인하지 않고
  순환 가능성만으로 새로운 종료성 결함을 주장하지 않았다.
- Expr_inst의 연산/cast 및 일부 nat 변환은 기존 width-zero bitstr_to_int 메커니즘에
  간접 의존할 수 있다. 이는 개별 root에 대한 입력 도달 증인이나 독립 결함 수가 아니다.
  TableAction_inst가 쓰는 strip_prefix는 고정 "."을 받는 비재귀 helper이므로
  strip_prefix_rec의 빈 패턴 재귀 증인이 아니다.
- Expr_inst/range와 Expr_inst/offset은 동일 ':' constructor head를 갖는다. 구체 literal
  후보에 대한 수작업 계산은 각각 3 W 5와 1 W 1이며, 고정 원 TRS에도 양 분기가 있다.
  overlap-candidate.txt/json과 overlap-trs-lines.txt를 참조한다. interpreter는 첫 성공
  규칙을 선택한다. 실제 ground fork/normal-form replay와 source rule priority 의미 계약은
  아직 확인되지 않았으므로 새 source/analysis 합류성 결함으로 확정하지 않았다.
- 일반 기능 의심과 부분 정의 경계는 functional-notes.txt에 분리했다. 신규 결함 집계 제외이다.

방법과 증거 경계
이것은 solver verdict를 보지 않고 진행한 동일 역사 버전의 사전 source review이다.
최종 noYES+MAYBE 집합의 전수 감사나 650 root 전체 조사 완료를 주장하지 않는다.
읽기와 수작업 추론은 의미 관련 검토이고, assemble_review.py는 coverage bookkeeping만 한다.
자동 dependency 목록은 원문에 나타난 함수·관계 이름의 textual index이다. 실행 가능한
call graph나 도달 가능성 증명으로 해석하면 안 된다.
새 확정 종료성 결함 0개, 새 확정 합류성 결함 0개이며 이는 결함 부재 증명이 아니다.

검증
TZ=Asia/Seoul taskset -c 14,15,30,31 python3 docs/research/2026-12-08-pre-fix-termination/source-review-surface-instantiation/assemble_review.py
verification.json: 888 checks passed, 124/124 root keys, 358/358 clause 위치 대조.
source-map exact records와 독립적으로 읽은 def/rule 시작 행을 대조했다.
protected-before.json/protected-after.json의 27개 고정 SHA가 동일하다
(관련 원문 21개, 기존 실행기 3개, source-map, 기존 claim ledger, 이전 aux review hash 목록).
추가 candidate 지원 파일의 SHA/구간은 candidate-evidence-files.json에 있다.
solver/interpreter/translator/build 실행은 모두 0회이며 CPU 14,15,30,31에서 가벼운 읽기와
bookkeeping만 수행했다. 이 디렉터리 외 기존 파일은 수정하지 않았다.
artifact-hashes.json은 이 검토 생성물의 마지막 해시 목록이며 자기 자신은 제외한다.
