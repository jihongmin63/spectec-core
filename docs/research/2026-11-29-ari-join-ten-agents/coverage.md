# 공통 경계 사례와 검증 수준

정적 sort, kind-only 문맥, 열린 항, 하나의 공유 치환, 최소 유한 JOIN 의미는 [COMMON.md](COMMON.md)에 고정했다. 아래의 수학적 증인·반례와 웹 판정은 다른 증거 층이다. 전체 번역 성공률을 계산하지 않는다.

| 경계 | 정확한 대표 사례/증인 | 연구 산출물 | 이번 웹 범위 |
|---|---|---|---|
| split witness | A<Val; a,b:Val; c:A; a→b,c; b→c if b↓x:A. 원본 b/c 기약. mutable 검사는 x=a에서 a→c와 a→b를 따로 사용 | B/report.md, H/report.md, I/report.md | B 좁은/넓은 증거 쌍, H product JOIN 쌍 |
| 좁은 바인더 후속 JOIN/RHS | b→d←c; h(c),h(d)→ok; start→x:A if b↓x ∧ h(x)↓ok. 같은 x=c로 두 조건과 RHS 공유, b→*c는 없음 | D/report.md, G/report.md | D 유한 환경 전체 양음성. G 합집합은 동일 계열로 중복 실행 안 함 |
| 반복 변수 | pair(d,e)↓pair(x,x)는 d/e 기약이면 불가능; e→d로 바꾸면 가능 | D/report.md, F/report.md | 준비 입력·수동 증인; 별도 웹 전체 반복변수 실행은 안 함 |
| 같은 치환의 서로 다른 후손 | a:A→d,e; pair(a,a)→pair(d,a)→pair(d,e). 두 복사본의 경로까지 동기화하면 정상 JOIN을 잃음 | I/report.md §5 | 수동 유한 증인. 원본은 이미 a에서 NO라 전체 NO를 이 속성의 검증으로 쓰지 않음 |
| p(z:B)→z | p(d)→d, p(Z:B)→Z; p(c:A)는 kind-valid지만 좁은 매칭 불가 | A/report.md, C/report.md | A 전체 relational p±; C profile 안정 제한 p± |
| 보조 항 대입 | isB(run(qd)), isB(tt), isB(varB(tt)) 실패. run(qp(isB(qd)))→run(qp(tt))는 실제 혼합항 경로지만 순수 원본 시작항의 후손은 아님 | A/report.md, I/review-A-B.md | 수동 역순수성/혼합항 검토. 전체 p 웹 MAYBE로 이 속성을 인증하지 않음 |
| kind 소실 | ca:A→db:B; p:A→A; p(z:A)→z. p(ca)→*db 및 p(ca)→p(db) 기약. 타깃 pa(db)→db는 잘못된 새 JOIN | C/profile-loss-negative.*, C/report.md | 원본 NO 증인과 타깃 YES 실측의 불일치 |
| kind 회복 | h(g(a))는 kind-only, g(a)→b:B 뒤 h(b):A→a. k(g(a)):A→k(b)는 sort 소실 | E/report.md, H/review-E.md | 실제 작은 단항 ground zipper±. 일반 kind 바인더 검증 아님 |
| 양쪽 문맥 축약 | f(g(a))→p와 f(g(a))→f(b)→q; p→q 추가가 양성 | E/report.md, H/review-E.md | zipper± |
| ground-empty sort의 열린 항 | S 결과 생성자 없음; f(x:S)→a,b. f(Z:S)의 두 기약 후손. a→b 추가가 양성 | F/report.md, I/review-F.md | F 전체 tiny frozen±; ground-only 해석으로 축소하지 않음 |
| 열린 변수 identity | varS(iz)와 varS(isu(iz))는 다름; 동일 ID만 반복 pattern에 match | F/report.md | ID 고정 질의 probe±만. 원본 전체 CR 결론 금지 |
| 자기/상호 조건 순환 | start→a,b; a→b if c↓d; c→d if a↓b. finite least 유도에 최초 발화 없음. 무조건 c→d만 추가해 양성 | I/report.md | 4/5규칙 전체 tiny 쌍 |
| 정적/계산 모듈 조합 | S={valid(ec/ed)→tt}; S 없는 C 자체 JOIN에는 조건부 start가 불가능. 합집합은 start→bad,d | G/report.md, G/review-D.md | C 단독/S 단독 웹 + 동형 D 음성 합집합 결과 |
| 생성 변수 freshness | f(identity0:B)→a if c↓x:A 및 f(z:B)→b. 기존 unfold가 idok(identity0)를 붙여 첫 가지 삭제. identity0→u 알파 변경으로 복원 | I/alpha-*.{source.json,ari,cops}, I/report.md | 실제 기존 생성 결과 + 수동 단계 증인. 이 쌍은 웹 미실행, 추상 frozen 반례 아님 |

과거 `kind-positive` 파일명과 expected=YES는 사용하지 않는다. 과거 정정 파일에 따라 전체 cat/cons 원본은 NO다. 증인은 `cat(cons(cat(cons(a,nil),b),nil),nil)`에서 `cat(cons(cons(a,b),nil),nil)` 및 `cons(cons(a,b),nil)`의 두 기약 후손이다. 이번 E의 다른 작은 양성 서명이나 속성 probe를 이 전체 사례의 성공으로 전용하지 않는다.

웹에 보낸 정확한 파일은 [results.md](results.md)에만 집계한다. 준비되었지만 보내지 않은 입력은 NOT-RUN이며, agent 보고서 작성 시점의 NOT-RUN은 이후 주 세션 측정과 구분한다.
