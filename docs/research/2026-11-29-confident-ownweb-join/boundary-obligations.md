# 경계 음성의 유도 검토와 측정의 구분

아래는 별도 합류성 검사기 실행 결과가 아닌, 생성한 실제 규칙의 유도 검토다.
웹 결과는 `results.md`를 우선한다. MAYBE를 이 논증으로 YES로 덮어쓰지 않는다.

## p의 일곱 금지 질의

서명은 `c:A, d:B, p:B→B`, `A,B<Val`이다. 순수 코드의 B 문법은
`qd | varB(finite-id) | qp(B-code)`다. `qc`와 `varA(i)`는 이 문법에 없다.

실제 root step 규칙은 `step(qp(z),z)→tt if isB(z)↓tt`다. 문맥 규칙은
`step(qp(u),qp(v))→tt if step(u,v)↓tt`다.

- `step(qp(qc),qc)`: 첫 규칙의 isB(qc)는 기약이며 tt가 아니다.
  둘째 규칙은 두 번째 인자의 머리가 qp가 아니어서 맞지 않는다.
- `step(qp(varA(iz)),varA(iz))`: 같은 이유로 막힌다.
- `step(qp(varB(iz)),varB(isu(iz)))`: 첫 규칙의 반복 z가 서로 다르고,
  둘째 규칙의 결과 qp 머리도 아니다. 두 ID에는 축약 규칙이 없다.
- `step(qp(tt),tt)`: isB(tt)는 기약이며 tt가 아니다.
- `step(qp(isB(qd)),isB(qd))`: 안쪽 술어들은 tt로만 줄어든다.
  줄이기 전에는 바깥 isB(isB(qd))가 성공하지 못하고, 줄인 후에도 isB(tt)는
  성공하지 못한다. 모든 안쪽 순서에서 원본 코드 B 항은 생기지 않는다.
- `step(qp(run(qd)),run(qd))`: run 머리는 어느 B 생성자 머리도 아니다.
  현재 fragment에는 run 규칙이 없다. 전체 번역에서도 run은 다시 run을
  결과로 내며 순수 코드로 벗겨지지 않는다. 후자는 일반 순수성 증명의 의무다.
- `step(qp(varB(tt)),varB(tt))`: isB(varB(tt))의 idok(tt)가 기약이다.

이는 임의의 보조 항 전체에 대한 귀납 정리를 끝낸 것이 아니라 명시한 일곱
질의의 거부 이유다. 정상 열린 질의의 z=varB(iz)는 idok(iz)→tt이므로 승인된다.

## kind의 세 금지 질의

`List<Text<Val`, `cat:Text Text→Text`, `cons:Val List→List`다.
원본 cat의 결과 선언은 List가 아니라 Text다. 코드 qcat의 root에는 실행
규칙이 없으므로 정적 sort 검사는 run/step을 호출하지 않는다.

- 회복 전 `isList(qcons(qa,qcat(qcons(qb,qnil),qnil)))`는 두 번째 인자의
  isList(qcat(...))를 필요로 한다. qcat는 List 반환 선언이 없어 거부된다.
  qcat의 원본 축약을 먼저 실행해서 정적 sort를 바꾸는 검사는 하지 않는다.
- 실패 항 `isList(qcons(qa,qcat(qa,qnil)))`도 같은 이유로 거부된다.
- `step(qcat(qa,qnil),qa)`는 cat(nil,ys)에도 cat(cons(x,xs),ys)에도 맞지
  않는다. 문맥 step은 qcat 머리를 유지하므로 결과 qa를 만들지 못한다.

실패 항 자체의 kind는 적법하다. 이 승인과 List 거부는 서로 모순되지 않는다.

## 왜 full run과 fragment를 혼동하지 않는가

이 입력의 step은 `(원본 출발 코드, 원본 결과 코드)`를 받아 tt를 반환하는
관계 표현이다. 원본의 서로 다른 결과 코드들이 step의 tt로 합쳐진다고 해서
원본이 합류라는 결론은 나오지 않는다. 전체 번역에서 원본 peak를 담는 것은
`run(Q(t))`의 축약이다. fragment 검사는 정적 sort/한 단계 승인만 검증하며,
원본 합류성 전달에는 반드시 run 경로의 반영 논증과 전체 타깃 검사가 필요하다.
