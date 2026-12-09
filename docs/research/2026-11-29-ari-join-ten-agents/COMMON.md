# 공통 연구 계약 — 2026-11-29 KST

제품 구현이 아닌 승인된 합성 연구다. 새 산출물은 이 디렉터리 아래 각 담당 하위 경로에만 추가한다. 기존 파일·기본 체크아웃·실행 중 AProVE·제품 코드·git 상태를 바꾸지 않는다. 웹 제출은 주 세션만 직렬로 수행한다. 각 agent는 웹에 CONFident 요청을 보내지 않는다. 새 checker/시뮬레이터·checker 수정·대형 스윕·실제 사양 업로드 금지. 문헌 검색은 가능하며 원전 링크와 정확한 전제를 남긴다. 설명은 한글로, 시각은 KST.

## 의미

유한 order-sorted 서명과 선언 기반 정적 typing. subsort는 포함 관계. 변수 σ(x:S)는 선언상 S인 원본 항으로 한 번 치환되고 모든 조건·RHS의 동일 변수 출현이 공유한다. 원본 항은 열린 항과 kind 적합하지만 sort가 없는 항을 포함한다. kind 항 안에서도 모든 위치의 문맥 축약을 허용한다. 정적 typing은 축약 가능성과 별개다.

JOIN s↓t는 유한 조건 유도로 허용된 축약의 대칭적 공통 후손: ∃u. s→*u←*t. 조건 유도는 최소 유한 유도이며 자기 조건을 순환적으로 정당화할 수 없다. matching/oriented 조건, innermost, ground-only 의미로 바꾸지 않는다. 명시적 서명 전제(단일 kind, 고유 arity, 과적재 부재 등)를 써야 하며 없는 일반성을 주장하지 않는다.

검증 핵심: (1) 모든 원본 단계의 모의 (2) 순수 번역 항의 모든 타깃 후손 불변식 (3) 타깃의 새 공통 후손에서 원본 JOIN 복호화 (4) 추가·반복 변수의 한 치환 및 열린 변수 identity (5) 임의 보조 항 대입·혼합 항 (6) 전체 타깃 합류와 원본 영역의 합류 구분. 전체 YES→원본 YES 정리, 관계 동치, 사례 증거, 속성 probe를 분리한다. MAYBE는 미증명이지 반례가 아니다.

## 이미 반박된 방법

A<Val; a,b:Val; c:A; a→b; a→c; b→c if b↓x:A.
원본은 NO: c/열린 A 변수로 b의 JOIN을 유한 유도할 수 없다. 전역 가드는 x=a로 isA(a)→isA(c)→tt와 b↓a(공통 후손 b)를 각각 만족시켜 잘못된 b→c를 만든다. 같은 변수여도 서로 다른 후손을 선택할 수 있다. 원본 단계 모의·순수성만으로 해결되지 않는다. 양성 대조는 b→c 한 규칙 추가.

## 공통 작은 사례 묶음

1. 위 split 음성/양성.
2. 좁은 바인더: A<Val; b,start,ok:Val; c,d:A; h:A→Val; b→d; c→d; h(c)→ok; h(d)→ok; start→x if b↓x:A ∧ h(x)↓ok. 양성 YES, start→bad:Val 추가 음성 NO. b↓c이지만 b→*c 불가하므로 일반 JOIN 확인.
3. 반복 변수: c,d,e:A, start,bad,good:Val; start→bad; start→good if pair(d,e)↓pair(x:A,x). d,e 기약이면 blocked YES, e 한 출현을 d로 바꾸면 enabled NO. 별도 a fork를 넣어 오염시키지 않는다.
4. A,B<Val incomparable; c:A; d:B; p:B→B; p(z:B)→z. p(d)→d, p(Z:B)→Z 허용, p(c), p(Z:A) 거부. 서로 다른 변수 ID로의 RHS 변경 거부. 보조 tt,isB(d),run(d),varB(tt) 대입 공격.
5. List<Text<Val; a,b:Text; nil:List; cons:Val List→List; cat:Text Text→Text. cat(nil,Y:Text)→Y; cat(cons(X:Val,XS:List),Y:Text)→cons(X,cat(XS,Y)). kind 회복 cons(a,cat(cons(b,nil),nil))→*cons(a,cons(b,nil)); 실패 cons(a,cat(a,nil)). 회복 전 List 승인 거부, cat(a,nil)→a 거부. 이 전체 계 기대 NO! 증인 cat(cons(cat(cons(a,nil),b),nil),nil)의 기약 후손 cat(cons(cons(a,b),nil),nil) 및 cons(cons(a,b),nil). 과거 kind-positive 명칭/expected YES는 오류.
6. 양 문맥: g(a)→b; f(g(a))→p; f(b)→q. NO(기약 p,q); 양성은 p→q 추가. 안쪽·바깥쪽 어느 순서도 허용.
7. 빈 sort S, f:S→V; a,b:V; f(X:S)→a,b. ground S 항 없이 열린 f(Z:S)에서 NO; 양성 a→b 추가. 모든 열린 항·identity를 보존해야 한다.

## 각 agent 제출물

자기 담당 하위 경로에 report.md: 독립 아이디어, 정확한 원본 선언·규칙, 정확한 번역 규칙(필요하면 작은 .ari/.cops), 원본/타깃 예상 판정, 실제 축약/JOIN 증인 또는 최소 반례, 지원 전제와 미증명 의무, 기존 후보와 중복 여부. 웹에 올릴 후보는 작고 양성/음성 쌍이며 한 변수만 변경한다. 규칙·조건·변수 공유·서명 arity가 일치하는 `(format CTRS join)` 및 `(CONDITIONTYPE JOIN)` 파일을 남긴다. 자기 후보를 다른 agent가 공격할 수 있도록 핵심 불변식을 명시한다. 타깃 전체 예상 판정이 불확실하면 단정하지 않는다.

## 기존 근거

작업트리 AGENTS.md 및 docs/superpowers/plans/2026-11-29-ari-join-confident-handoff.md를 먼저 읽는다. 최신 docs/research/2026-11-29-confident-ownweb-join/README.md, results.md, validation.json, expectation-corrections.json. 이전 22회 = YES 8/NO 7/MAYBE 7, 속성 probe 포함. frozen split과 유한 바인더/반복 변수에 제한적 성공, 전체 frozen binder 양성/p/kind는 MAYBE. 기존 도구 결과는 UNVERIFIED-TOOL이며 원본 자동 YES 승격 없음.

웹 서비스 http://zenon.dsic.upv.es/confident/; 주 세션 독점. 기본 120초, 명시적 TIMEOUT만 같은 입력 300초 재시도. 입력·raw·서비스 라벨·KST·해시를 새 파일로 저장한다.
