역사 버전 static-runtime / P4 IR 원문 사전 검토

대상 commit: 8b5bb4d5b965340b2e7b9b9ee3c749b2292ac586
source-map SHA-256: 57562f92932b21f190a69b005ecb1cba4bce8ed0c9cad462dc4fe04565136c77
모든 시각은 KST이며 검증 프로세스는 CPU 14,15,30,31에 제한했다.

source-map에서 원문 선언이 2-static-runtime/* 또는 4-p4-ir/*에 속하는
145개 root를 전부 검토했다. 2-static-runtime 81개, 4-p4-ir 64개이며
함수 root 141개와 관계 root 4개다. 같은 선언을 공유하는 specialization은
묶어서 116개 원문 선언과 모든 clause 524개를 실제 읽었다. 대상은 17개
파일의 중복을 제외한 선언/clause 원문 1,901행이다. 7개 선언 그룹의
specialization root도 root-coverage.tsv에 각각 별도 행으로 보존했다.

이 검토는 solver verdict를 보지 않은 사전 검토다. 최종 noYES+MAYBE
집합의 전수 진단이 완료된 것이 아니다. 관찰은 유한하고 타입이 맞는
원문 구조의 직접재귀, 상호호출, 후보 진행측도, 경계값, 문법상 겹침에
대한 것이다. unsorted export TRS의 종료성 인증서나 합류성 증명이 아니다.
새 비종료·비합류의 유한 증인은 만들지 않았으며 새 결함도 확정하지 않았다.
일반 기능 문제로 범위를 넓히지 않았다.

구체 관찰과 근거행

- O01: 2.2.3-type-aux.spectec의 is_defaultable_typeIR L42–55,
  is_equalable_typeIR L62–76, is_assignable_typeIR L83–89는 구체
  분기와 최종 wildcard가 문법상 겹친다. 최종 분기에 otherwise가 없다.
  dispatch/생성 guard와 실제 유한 분기 증인을 확인할 후속 후보이다.
- O02: 4.1-ir-call-helper.spectec L13–51에서 default membership
  L24와 optional membership L37는 상대 목록의 비소속을 요구하지
  않는다. 같은 name이 두 목록에 있는 경계는 후속 확인 대상이다.
  재귀 자체는 parameter tail을 소모한다.
- O03: 같은 파일 L106–130의 named argument 패턴과
  4.2-ir-call-overload.spectec L29–30의 패턴은 문법상 중복 가능성이
  있지만 해당 분기의 결과 형태는 같다. 비합류로 분류하지 않는다.
- O04: 2.1.2-value-aux.spectec L134–154, L180–199에서 폭 0 또는
  n_var=0이면 비트 길이는 엄격히 감소하지 않는다. 원래 value tree와
  field/value 목록, helper 단계가 적합한 후보 측도이다.
- O05: 2.5.2-type-subst.spectec L96–99의 NAME 치환은 lookup
  결과를 다시 재귀 치환하지 않는다. 순환 치환 map만으로 이 clause의
  무한 확장을 추론할 수 없다. 나머지는 원래 nested type을 순회한다.
- O06–O07: fresh_typeIds의 0/n≠0(L54–57), joins_ctk의 0/1/2와
  긴 목록(L20–25), specialization의 explicit/argument 개수 guard,
  Type_alpha의 좌측 not-typedef guard(L50–53)를 경계 근거로 기록했다.
- O08: 4.2-ir-call-overload.spectec L207–234, L253–280의
  MATCH/NOMATCH 모두 map tail로 재귀한다. 최종 후보 eps/singleton
  매칭의 부분성은 비종료와 구분한다. 범위 밖 getter는 별도 의무다.
- O09: 4.3-annotation.spectec L113은 범위 밖 strip_suffix와
  strip_prefix로 이어진다. L127–142의 검색은 annotation prefix를
  줄인다. 외부 helper의 종료성은 이번 범위의 결론에 포함하지 않는다.
- O10: 4.4-ir-subexpression.spectec L29–31은 현재 항을 출력에
  넣지만, 뒤의 재귀는 원래 AST 자식을 방문한다. 생성 출력의 증가를
  입력 재귀의 증가로 해석하지 않는다.

각 선언의 나머지 직접재귀·상호호출·경계·겹침 관찰은
manual-notes.json과 declaration-review.tsv에 모두 기록했다.
관찰 요약 10개는 observations.json에 정확한 원문, 근거행, 관련
선언 ID와 모든 root를 포함한다. 문법상 호출 SCC는 탐색용 색인이다.
고차 인자의 실제 치환과 범위 밖 호출까지 닫힌 의미론적 그래프가 아니다.

산출물 탐색

- root-coverage.tsv/json: 145개 root를 선언 그룹에 연결한다.
- clause-coverage.tsv: 원문 clause 524개를 각각 식별하고 읽은 범위를 보존한다.
- declarations.json: 선언과 모든 clause의 원문, 행, 파일 SHA, root, 수동 메모.
- source-excerpts.txt: 사람이 읽을 수 있는 선언별 전체 clause 원문.
- manual-notes.json / declaration-review.tsv: 116개 선언별 수동 검토.
- observations.json: 근거를 인용한 주요 관찰 10개와 후속 의무.
- call-edges.json / coverage-summary.json: 문법상 호출 색인 및 정확한 coverage.
- validation.json: coverage·참조·원문 및 source-map SHA의 최종 검증 결과.
- artifact-hashes.json: 이 파일 자체를 제외한 검토 산출물의 SHA-256.

재현 방법

TZ=Asia/Seoul taskset -c 14,15,30,31 python3 -B \
  docs/research/2026-12-08-pre-fix-termination/source-review-static-ir/validate_review.py

validate_review.py는 읽기 전용으로 위 계약을 확인하고 JSON 결과를 출력한다.
build_review.py는 이미 작성한 수동 메모와 source-map으로 coverage 산출물을
다시 만드는 가벼운 도구다. 원문 읽기/이해를 대신하는 자동 검토기가 아니다.
기존 고정본을 재작성하면 타임스탬프/해시가 바뀌므로 freeze 후에는 실행하지 않는다.

최종 측정 후에는 실제 noYES+MAYBE 집합을 이 root coverage와 연결하고,
필요한 각 생성 입력·helper·guard를 별도로 확인해야 한다. 현재 기록만으로
그 후속 단계가 완료되었다고 표시해서는 안 된다.
