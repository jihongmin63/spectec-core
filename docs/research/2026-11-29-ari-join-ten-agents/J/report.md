# J 독립 보고 — 일반 번역의 제약과 frozen relational 후보

작성: 2026-11-29 KST. 이 보고서는 A/G/H/I 및 다른 이번 연구 agent의 보고를 **읽기 전에** 작성했다. 기존 `COMMON.md`, 인계 문서, 2026-11-28 전역 가드 반례, 기존 ownweb 입력 문법만 읽었다. 제품 코드·기존 생성기·기존 결과·git은 수정하지 않았다. CONFident 웹에는 제출하지 않았다. 새 semantic checker/시뮬레이터도 만들지 않았다.

## 1. 독립 결론과 주장 수준

1. **일반 order-sorted CTRS → unsorted JOIN CTRS가 불가능하다는 근거는 없다.** 전역 membership 가드의 실패는 그 번역 계열의 실패다. 유한 정적 typing과 유한 조건 유도는 구문 자료와 관계로 표현할 수 있다. undecidability 자체도 유효한 번역의 불가능성을 뜻하지 않는다.
2. 좁은 변수·추가 변수·반복 변수·열린 항·kind-only 문맥과 sort 회복을 그대로 유지하는 **frozen relational 번역 정리 초안**을 아래에 제시한다. 이 초안의 명시적 범위는 단일 kind, 유한 sort poset, 비과적재, 고유 arity, 무속성 1차 JOIN CTRS다. 핵심은 조건을 matching/oriented로 바꾸지 않고 `run(Q(s)) ↓ run(Q(t))`로 보존하는 것이다.
3. 원본 단계 모의보다 강한 순수 run 영역의 관계 동치와 모든 타깃 공통 후손의 복호화를 논증한다. 더 나아가 pure-data 역축약 불가능성과 영구적인 활성 위치 분해가 성립하면 **전체 타깃 CR ⇔ 원본의 모든 열린·kind 항 CR**이라는 정리 초안이 나온다. 아래 증명은 수학적 초안이며 별도 검토 대상이다. CONFident 성공·인증 정리·제품 구현 완료를 주장하지 않는다.
4. 직접 가드 번역을 유지하는 더 싼 제한 fragment도 있다. 모든 원본 축약에서 정적 sort membership이 새로 회복되지 않는다는 역폐쇄 전제와 열린 변수 코딩을 넣으면 split-witness 오염을 차단한다. 이 fragment는 kind-only 문맥을 포함하지만 **cat의 sort 회복은 배제**한다. 일반 해법 후보는 2번이다.

동봉 `frozen-split-{negative,positive}.{ari,cops,source.txt}`는 아래 frozen relational 규칙을 그대로 쓴 작고 정확한 양음쌍이다. 웹 미실행이며, 기대 판정은 각각 NO/YES다. positive는 원본/타깃 모두 한 개의 무조건 `b→c` 규칙만 추가한다.

## 2. 정확한 원본 의미와 전제

원본 서명 Σ는 유한 sort poset와 **한 kind K**를 갖는다. 각 연산자 f는 한 고정 arity와 한 선언 `f:S1…Sn→S`를 갖는다. 각 선언을 K 레벨로 올린 적용을 허용하므로, Σ의 모든 K 항을 다루되 그중 일부만 정적 sort를 갖는다. 연산자 이름이 원래부터 여러 arity에 쓰이면 먼저 구분되어야 한다. 여기서는 AC/단위원/owise/전략/내장 이론/다른 kind/과적재는 없다.

변수는 `(선언 sort S, 고유 ID n)`로 식별되는 가산 무한 집합이다. 같은 변수의 모든 출현은 동일한 σ(x:S)를 공유하며 σ(x)는 원본 선언으로 정적으로 S인 열린 원본 항이다. 규칙은 `l→r if ∧i si↓ti`이며 l은 비변수이고 모든 항의 kind는 K다. 변수는 LHS 밖 조건·RHS에만 추가로 나타날 수 있다. RHS의 sort 감소나 종료성은 요구하지 않는다.

원본 축약은 K-적합한 **모든 위치**의 문맥 폐쇄다. JOIN은 `∃u. s→*u←*t`이며 모든 조건 증명은 최소 관계의 유한 증명 트리다. 자기 조건의 순환 증명을 허용하지 않는다. 열린 변수 자체는 별도의 규칙이 일치하지 않는 한 기약이고 identity가 유지된다.

위 전제는 문제의 모든 요구를 유지하지만, 여러 kind와 과적재를 아직 포함하지 않는다. 이 제한을 감춘 채 일반 order-sorted 전체에 대한 완료를 주장하면 안 된다.

## 3. 번역의 완전한 규칙 스키마

### 3.1 자료 서명과 변수 identity

원본 연산자 f마다 새 자료 생성자 `q_f/n`를 한 개 만든다. 원본 변수 x=(S,n)는 새 생성자 `v_S(num(n))`로 옮긴다.

```text
Q(f(t1,…,tn)) = q_f(Q(t1),…,Q(tn))
Q(x:(S,n))   = v_S(num(n))
num(0)=iz; num(n+1)=isu(num(n))
```

`q_f`, `v_S`, `iz`, `isu`는 원본 기호 및 모든 보조 기호와 충돌하지 않는다. **어느 자료 생성자도 어떤 규칙의 LHS root가 아니다.** 원본 열린 변수는 코딩된 자료가 되어 타깃에서는 ground지만 원본 의미를 ground-only로 제한한 것이 아니다. `v_B(iz)`와 `v_B(isu(iz))`는 다른 원본 변수이고, 동일 변수의 반복은 동일한 자료 항이다. 원본 변수와 규칙의 메타변수를 혼동하지 않는다.

타깃 실제 변수 X는 번역 규칙의 메타변수로 쓰며, 적용 때 원본 항의 코드를 받는다. ID를 하나의 임의 상수 `identity0`로 통합하지 않는다. 모든 ID를 위 무한 numeral 언어로 유지한다.

### 3.2 고정 자료의 정적 recognizer

모든 조건은 아래에서 `↓tt`인 실제 JOIN이다. tt는 새 기약 상수다.

```text
idok(iz) → tt
idok(isu(N)) → tt if idok(N)↓tt

is_S(v_S(N)) → tt if idok(N)↓tt
kind(v_S(N)) → tt if idok(N)↓tt

S<U:  is_U(X) → tt if is_S(X)↓tt

f:S1…Sn→S:
  is_S(q_f(X1,…,Xn)) → tt if ∧j is_Sj(Xj)↓tt
  kind(q_f(X1,…,Xn)) → tt if ∧j kind(Xj)↓tt
```

0항 선언은 빈 조건이다. kind 규칙은 sort 조건을 요구하지 않는다. 따라서 정적 sort가 없는 `q_cat(q_a,q_nil)`도 원본 kind 항으로 인정하며, `is_Text`에는 승인되지 않을 수 있다. kind recognizer와 sort recognizer를 합치지 않는다.

### 3.3 원본 root step과 문맥 step

원본 규칙의 모든 변수 x:S를 타깃 메타변수 X로 옮기는 패턴 연산을 Q라 쓰되, 실제 원본 열린 항 인코딩과 구별한다. 규칙 안의 x는 `v_S`가 아니라 X다. 모든 변수는 조건/RHS에만 나타나도 가드한다.

```text
l→r if ∧i si↓ti
  ↦ step(Q(l),Q(r)) → tt
       if ∧{is_S(X)↓tt | 모든 원본 규칙 변수 x:S}
          ∧ ∧i run(Q(si))↓run(Q(ti))
```

각 양수 arity 자료 생성자 q_f와 각 인자 위치 i에 정확히 한 context schema를 추가한다.

```text
step(q_f(X1,…,Xi,…,Xn), q_f(X1,…,Y,…,Xn)) → tt
  if ∧j kind(Xj)↓tt ∧ kind(Y)↓tt ∧ step(Xi,Y)↓tt
```

양쪽의 다른 인자 Xj는 **동일한 메타변수**다. 이 규칙은 바깥 항 전체에 정적 sort를 요구하지 않는다. 따라서 kind-only 문맥의 축약을 보존하고 안쪽/바깥쪽 순서를 모두 허용한다. ID나 v_S의 인자 위치에는 원본 문맥 규칙을 생성하지 않는다. 원본 변수 이름의 ID는 원본 항의 축약 위치가 아니기 때문이다.

실행 wrapper 규칙은 한 개다.

```text
run(X) → run(Y)
  if kind(X)↓tt ∧ kind(Y)↓tt ∧ step(X,Y)↓tt
```

Y는 LHS에 없는 추가 타깃 변수다. 의미상 한 치환이며, kind/step 조건이 같은 Y를 공유한다. `run→자료`, `run→tt`, `step→run`, 자료 생성자→무언가인 규칙은 없다. 모든 보조 규칙 RHS는 **tt 또는 run(…)**다.

이것은 helper 이름만 바꾼 전역 가드가 아니다. membership 가드의 인자는 **원본 축약을 하지 않는 자료**이고, 원본 축약은 run 내부 인자를 root 전이로 교체할 때만 발생한다. 원본 조건 JOIN을 방향성 검사로 바꾸지 않았으며, innermost나 context-sensitive 전략도 요구하지 않는다.

## 4. 핵심 불변식과 증명 초안

### 4.1 자료로의 역축약 불가능성

D를 모든 정당한 원본 K 항의 Q 코드, I를 numeral ID 언어라 하자. D와 I의 root 생성자는 서로 구별된다. 정당한 `v_S(I)`만 D에 넣는다. 원본 규칙 메타변수와 달리 타깃 자유 변수는 D나 I에 속하지 않는다.

- D/I 자료 자체는 모든 위치에서 기약이다. q/v/숫자 생성자 root 규칙이 없고 자료 내부에도 보조 기호가 없다.
- D 밖의 항은 축약으로 D에 들어갈 수 없다. I 밖도 축약으로 I에 들어갈 수 없다. 보조 root를 줄이면 tt 또는 run으로 남아 둘 다 자료가 아니며, constructor 밑의 잘못된 자식은 그 위치에서 자료가 되지 못한다. target 자유 변수도 기약이다.
- `v_B(tt)`, `v_B(isB(qd))`, `q_f(run(qd))`, `run(qd)`, `tt`, bare ID의 원본 항 대입 공격을 위 구조로 거부한다. 단순히 현재 root가 자료인지 확인하는 것만으로는 부족하다. 모든 자식과 ID 언어를 검사해야 한다.

이는 가장 중요한 공격 지점이다. 어떤 보조 규칙이라도 RHS를 순수 q 자료/숫자/원본 변수 코드로 바꾸면 이 증명은 무효다. 예를 들어 `run(X)→X`는 금지된다.

### 4.2 정적 typing과 kind의 정확성

위 불변식과 유한 조건 증명 크기 귀납으로 임의의 타깃 항 U에 대해:

```text
idok(U)↓tt   iff U∈I
kind(U)↓tt   iff U=Q(t), t는 원본 K 항
is_S(U)↓tt   iff U=Q(t), Γ⊢t:S
```

tt가 기약이므로 각 JOIN은 해당 recognizer의 tt 도달성과 같다. 성공 전 인자 내부에서 보조 축약을 시도해도 D/I 밖을 안으로 바꾸지 못하므로 결과가 달라지지 않는다. 성공은 고정 자료의 원래 typing tree로 복원된다. subsort poset는 비순환이지만, 더 일반적인 재귀 조건에도 최소 유한 유도만 사용하므로 순환 자체가 성공 증거가 되지 않는다.

### 4.3 step와 JOIN의 상호 귀납

`step(Q(t),Q(u))↓tt iff t→R u` 및 `run(Q(t))→*run(Q(u)) iff t→R* u`를 **유한 증명 트리의 크기**에 대해 상호 귀납한다.

정방향 step 성공에서 root로 tt를 만드는 마지막 규칙은 원본 root rule 또는 context rule이다. 자료 인자는 기약이므로 다른 위치의 축약으로 일치 양상을 바꿀 수 없다. root rule의 모든 변수 가드에서 하나의 정적으로 정렬된 σ를 복호화하고, 각 run-JOIN 조건은 더 작은 증명에서 원본 JOIN으로 복원한다. context rule은 정확한 한 위치의 원본 축약으로 복원한다.

역방향은 원본 규칙/문맥의 유한 유도에 같은 스키마를 적용한다. 실제 JOIN의 공통 후손 u를 `run(Q(u))`로 옮긴다. 모든 추가 변수는 하나의 코드 대입이며 반복 출현도 동일 코드를 쓴다. 조건이 자기 자신을 무한히 요구하면 더 작은 유한 증명을 만들 수 없어 타깃에서도 실패한다.

### 4.4 모든 새 target common descendant의 복호화

단순히 원본 step을 모의했다는 것으로 끝내지 않는다. 순수 시작 `run(Q(t))`는 어떤 후손도 항상 `run(Q(u))`이며 t→R*u다. 내부 Q(t)는 기약이고 root run 규칙은 kind 가드 때문에 순수 D의 Y만 받는다. run root는 영구히 남고 자료/tt로 빠지는 규칙이 없다.

따라서 `run(Q(s))↓run(Q(t))`의 **임의** 공통 후손 w는 반드시 `run(Q(u))`다. 양 경로를 복호화하면 s→*u←*t다. split-witness처럼 두 독립 후손에서 typing과 JOIN 증거를 모으는 틈이 없다. 이로부터 곧바로 전체 타깃 CR⇒원본의 모든 열린·kind 항 CR이 나온다.

### 4.5 전체 target CR의 역방향 — permanent skeleton 정리 초안

전체 target에는 원본 image 밖의 임의 혼합 항과 타깃 자유 변수도 있다. 단순히 D나 순수 run 영역의 CR을 보인 뒤 전체 CR로 비약하면 안 된다. 다음 분해가 추가로 필요하다.

- 순수 D/I 인자를 받은 recognizer/step는 내부 축약이 없고 가능한 root 결과는 오직 tt다.
- 순수 D 인자를 받은 run은 원본 관계와 동형이다.
- 자료가 아닌 인자를 가진 보조 root는 앞으로도 필요한 인자가 순수 D/I가 될 수 없어 **영구히 비활성**이다. 그 안쪽의 보조 항은 계속 축약할 수 있다.
- 따라서 임의 유한 target 항은 영구히 비활성인 문맥 skeleton과 서로 포개지지 않는 활성 leaf(순수 run 또는 순수 인자의 보조 술어)로 유일하게 분해된다. 활성 술어는 tt가 되고, 활성 run은 순수 run으로 남는다. 어느 것도 바깥 skeleton을 활성화하지 않는다. 서로 다른 leaf의 변화는 복제/삭제/동일시되지 않는다.

원본이 모든 열린·kind 항에서 CR이면 각 run leaf는 CR이고 각 술어 leaf는 자명하게 CR이다. 유한 두 축약열의 각 leaf 결과를 독립적으로 합쳐 같은 skeleton에 넣으면 공통 후손을 얻는다. **이 permanent-skeleton 분해를 정식으로 확인한다는 전제 아래 전체 target CR⇔원본 CR**이다. 아직 별도 수학 검토나 인증은 받지 않은 초안이다. 전체 타깃 CR⇒원본 CR에만 필요한 4.4의 run-image 불변식과 이 역방향의 더 강한 의무를 분리한다.

## 5. 구체 양음쌍과 실제 유도

원본 음성의 전체 선언/규칙:

```text
A<Val; a,b:Val; c:A
R-: a→b; a→c; b→c if b↓x:A
R+: R-와 무조건 b→c 한 개 추가
```

R-에서 x:A는 c나 A-선언 열린 변수를 포함하는 정적 A 항이어야 한다. 이 서명은 상수만 있으므로 c와 열린 A 변수들뿐이다. 마지막 규칙이 처음 성공하는 유한 유도 아래에서는 b가 기약이다. 어느 적격 x와도 JOIN이 없어 이 규칙은 발화하지 않는다. a→b와 a→c가 서로 다른 기약 후손이므로 원본 NO다. R+는 a→b→c와 a→c이며 모든 나머지 원본 항(변수)은 기약이므로 YES다.

동봉 번역의 핵심 규칙은 다음과 같다. 나머지는 정확한 is/kind/ID 선언 규칙이며 파일에 모두 있다.

```text
step(qa,qb)→tt
step(qa,qc)→tt
step(qb,qc)→tt if isA(X)↓tt ∧ run(qb)↓run(X)
run(X)→run(Y) if kind(X)↓tt ∧ kind(Y)↓tt ∧ step(X,Y)↓tt
```

음성에서 `run(qa)→run(qb)`, `run(qa)→run(qc)`는 조건 없는 step 두 증인으로 유한 유도된다. `isA(qa)↓tt`는 **불가능**하다. qa 자체는 자료이고 `run(qa)`의 분기가 qa 안에서 일어나지 않는다. `isA(X)↓tt`인 X는 qc 또는 `vA(num(n))`뿐이며 `run(qb)`와 JOIN하지 않는다. step(qb,qc)의 최초 유한 성공을 가정하면 더 낮은 조건에서 다시 그것이 필요하여 모순이다. `run(qb)`, `run(qc)`는 서로 다른 기약 후손이다. 따라서 타깃 NO다.

양성에서는 한 개의 무조건 `step(qb,qc)→tt`로 `run(qb)→run(qc)`가 가능해진다. 전체 target YES 기대는 4.5뿐 아니라 이 작은 계의 직접 논증으로도 확인된다. 순수 run의 유일한 비자명 peak가 run(qa)의 b/c 분기이고 c로 합친다. 나머지 순수 술어는 tt 하나로만 줄며, 혼합 항은 영구 skeleton으로 분해된다. 모든 규칙 축약은 qa>qb>qc의 상수 가중치와 양수 기호 크기로 감소하므로 이 예는 종료하기도 한다. 웹/로컬 checker 실행 결과는 아니다.

## 6. 요구 경계의 일반 스키마 적용

| 요구 | frozen relational 처리/증인 | 남은 조건 |
|---|---|---|
| 좁은 binder의 후속 JOIN/RHS | `start→x if b↓x:A ∧ h(x)↓ok`는 `step(qstart,X)→tt if isA(X)↓tt ∧ run(qb)↓run(X) ∧ run(qh(X))↓run(qok)`다. 하나의 X를 끝까지 공유한다. b→d←c인 비방향 JOIN을 그대로 인정한다. | Q 안 자료는 고정, sort recognizer 정확성 |
| 반복 변수 | `pair(d,e)↓pair(x,x)`는 `run(qpair(qd,qe))↓run(qpair(X,X))`다. 두 X는 같은 코드다. 반면 원본이 x 대입 항을 두 위치에서 각각 다르게 축약할 수 있으면 run context 규칙도 같은 현상을 허용한다. | 동일 코드와 각 출현의 문맥 축약을 혼동하지 않음 |
| 열린 p(Z:B)→Z | `p:B→B; p(z:B)→z`는 `step(qp(X),X)→tt if isB(X)↓tt`. `X=vB(num(n))`에서 `run(qp(vB(num(n))))→run(vB(num(n)))`. `vA`, `vVal`, tt, run, isB, 잘못된 ID 대입은 실패한다. | B 가산 ID 코드 모두 유지 |
| 빈 sort | `S` ground 상수가 없어도 `vS(num(n))`는 열린 변수 코드로 isS 성공. `f(X:S)→a,b`는 `run(qf(vS(iz)))→run(qa),run(qb)`의 NO를 보존한다. | finite 대표 상수 하나로 모든 identity를 합치지 않음 |
| kind 회복 cat/cons | sort 없는 안쪽 cat 코드도 kind를 통과한다. context-step가 임의 K 자식을 옮겨 회복 전/후 모두 같은 문맥 위치를 유지한다. 좁은 변수 바인딩은 별도 isS가 정적 입력 코드를 검사한다. | `cat(a,nil)`의 잘못된 Y:Text 대입은 isText(qnil)에서 거부 |
| 안쪽/바깥쪽 fork | `g(a)→b; f(g(a))→p; f(b)→q`는 root-step 및 f 문맥-step를 각각 주어 `run(qf(qg(qa)))→run(qp),run(qq)`를 그대로 만든다. | 순서/전략 강제 없음 |
| 보조/혼합 대입 | `step`, `run`, `isS`, tt가 q 자료로 돌아가는 규칙이 없어 sort/kind 성공 불가. | 이름 충돌 없고 실제 생성기가 모든 메타변수를 가드해야 함 |

공통 cat 계가 NO라는 정정도 이 번역을 적용할 때 유지된다. 원본 증인 `cat(cons(cat(cons(a,nil),b),nil),nil)`의 두 기약 후손은 context/root step로 각각 run 코드가 되며, run-image 불변식상 새 JOIN으로 감출 수 없다. 이 행을 양성 계라고 부르지 않는다.

## 7. 더 작은 제한 fragment와 실패 경계

직접 `l→r if 조건∧is_S(X)↓tt`를 쓰되 source 기호가 활성인 방식은 다음 전제를 넣으면 별도 후보가 된다.

```text
(no recovery) 모든 원본 t→u, 모든 sort S에서 Γ⊢u:S ⇒ Γ⊢t:S
```

열린 변수는 `vS(num(n))`로 코딩하고 ID/보조 기호를 분리해야 한다. 모든 원본 변수에 가드를 붙이며 LHS는 비변수다. 성공 guard가 t의 축약 후 S 항을 검사해도 no-recovery로 처음부터 t:S임을 복원한다. 유한 증명 크기에 대한 순수성/typing/step 상호 귀납으로 원본 image 관계 일치와 target CR⇒source CR을 얻는 방향이다. 이 역시 새 JOIN을 복호화해야 하며 단계 모의만으로 끝내지 않는다.

더 강하고 선언/규칙으로 확인 가능한 충분조건은 모든 적격 변수 대입에 대해 LHS/RHS의 **전체 정적 sort 집합이 같다**는 것이다. sort 집합은 유한 poset의 상향 폐쇄 profile이고, 각 연산자 선언의 typing은 자식 profile만 보므로 이 등식은 모든 kind 문맥에서 유지된다. 이 보고서는 이를 검사하는 코드를 만들지 않았다.

이 fragment에는 좁은 데이터 binder와 추가 변수, 반복 변수, 열린 항, sort가 없는 바깥 문맥도 남길 수 있다. 예를 들어 minimal B에서 `p:B→B; p(z:B)→z`는 B/Val membership을 보존한다. `h:B→Val; h(c:B)→ok:Val`도 허용할 수 있다. 그러나 `a:Val→c:A`, `cat` kind 회복, 낮은 subtype 값을 돌려주는 broad-sort collapse는 no-recovery를 위반할 수 있다. 따라서 전역 가드 실패를 고치는 일반 해법으로 제안하지 않는다.

bare erasure는 extra variable을 금지해도 충분하지 않다. 정확한 작은 반례는:

```text
A<Val; a:A; b,c,start:Val; p:A→Val
start→p(b); start→c; p(x:A)→c
```

원본의 p(b)는 kind-only이고 기약이므로 start의 p(b)/c 분기는 NO다. 무정렬 erasure는 p(b)→c를 허용하여 target은 종료·합류한다. 이 원본은 kind-only RHS를 허용한다는 본 연구 계약을 쓴다. 따라서 'LHS에 모든 변수가 있다', '추가 변수가 없다'만으로 kind 항 전체 CR 반영을 주장할 수 없다.

## 8. 원전과 그 적용 범위

- [Gutiérrez–Lucas–Vítores, FSTTCS 2021, Confluence of Conditional Rewriting in Logic Form](https://drops.dagstuhl.de/entities/document/10.4230/LIPIcs.FSTTCS.2021.44): §3의 Herbrand식 모델은 원래 변수도 fresh constant로 확장하여 열린 조건 축약을 다룬다. 이는 열린 변수를 자료로 구분하는 접근의 문헌 근거이지, 본 frozen exporter나 sort/JOIN/전체 target CR 정리를 직접 증명하는 논문은 아니다.
- [Felgenhauer–Middeldorp–van Oostrom–Zankl, Layer Systems for Proving Confluence](https://arxiv.org/abs/1404.1225): many-sorted persistence와 order-sorted 확장에 대한 반례·추가 조건을 구분한다. 따라서 기존 type-removal 정리를 본 order-sorted conditional/kind 계약에 무전제 적용할 수 없다. 본 보고서의 skeleton 논증은 별도 증명 초안이다.
- [Meseguer, Order-Sorted Rewriting and Congruence Closure](https://www.ideals.illinois.edu/items/79112/bitstreams/207611/data.pdf): §3의 OS rewriting/§4의 reduction은 구체 논리와 서명 전제를 갖는다. equational satisfiability 감소나 MEL faithful embedding을 finite least JOIN의 rewrite 관계 동치로 바꾸어 인용하지 않았다.

## 9. 미완료와 다음 검토

- 다중 kind에서는 `kindK`별 문맥·연산자 kind profile가 필요하다. 과적재는 단순히 선언별 q 기호를 새로 만들면 원래 동일 syntax를 서로 다른 항으로 갈라 JOIN을 잃을 수 있다. 같은 syntax의 typing 가지를 유지하는 별도 정의가 필요하다.
- 4절 정리 초안, 특히 arbitrary mixed target의 foreign-node permanence와 skeleton 분해를 독립 검토해야 한다. pure-data recognizer에 누락 가드가 하나라도 있거나 RHS에 자료 생성이 허용되면 실패한다.
- 동봉 작은 ARI/COPS는 웹 제출·수용 확인·실측을 하지 않았다. 도구가 MAYBE/Unknown을 주면 정리를 반박한 것도 성공한 것도 아니다.
- 이 보고서 저장 및 해시 후 A/G/H/I를 읽고 별도 `review-GHI.md`에서 중복·정리 전제·추상 설계/실제 생성기 결함을 구별할 예정이다. 독립 본문은 그 뒤 수정하지 않는다.
