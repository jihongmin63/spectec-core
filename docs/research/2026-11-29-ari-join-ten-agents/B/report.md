# B — 정적 증거와 계산을 분리한 유한 유도 증거 번역

작성: 2026-11-29 15:40 KST 이후. 작업트리 `/root/.codex/worktrees/fcd5/spectec-core`, 지정 HEAD `2b913d6c032afd066f09c42a76ef9a21396b4b58`. 제품 구현·git 작업·외부 제출·AProVE 실행은 하지 않았다. 다른 agent 후보는 읽지 않았다.

## 1차 결론과 판정 범위

**typing 증거만 붙이고 증거 검사 대상이 계산하도록 두는 안은 실패한다.** 증거와 계산의 불일치를 막으려면 검사 대상이 원본의 불변 구문 코드여야 한다. 한 단계 더 나아가 원본의 유한 step/reach/JOIN 유도도 불변 증거로 전달하면, 계산은 `run(Q(t))`에서만 일어나고 모든 보조 검사는 불변 데이터만 소비하도록 분리할 수 있다.

아래 두 가지를 구분한다.

- 새 작은 16-rule 쌍: 정확한 ARI/COPS를 작성했다. 좁은 음성은 수학적 기대 NO, 넓은 양성은 수학적 기대 YES다. 실제 축약·불가능성 논증을 아래 적었다. **외부 도구 미실행**이며 서비스 수용·판정 확보를 주장하지 않는다.
- 일반 스키마: 유한 원본 유도를 증거 데이터로 검증한다. 원본 단계 모의, 역순수성, 새 JOIN 복호화의 증명 골격을 제시한다. 일반 정리의 완전한 형식 증명·구현·실용성 검증은 미완료다. 이 결과로 원본 YES를 자동 승격하면 안 된다.

타깃의 `step/reach/jcheck` 등은 제안된 CTRS의 함수 기호다. 별도 검사기·시뮬레이터 프로그램은 만들거나 실행하지 않았다.

## 1. 실패하는 단순 typing 증거 부착

원본 선언과 규칙:

```text
A < Val; a,b:Val; c:A
 a → b
 a → c
 b → c if b ↓ x:A
```

A 원본 항은 c 또는 열린 A 변수다. 최소 유한 조건 유도에서 b의 JOIN 상대가 될 수 없다. 따라서 `a→b`, `a→c`의 b,c는 서로 다른 기약항이며 원본은 NO다.

다음은 증거를 정적으로 보이게 붙였지만 실패하는 정확한 타깃이다. 타깃은 단일 sort이며 모든 변수는 무제한 치환된다.

```text
fun a,b,c,pa,tt : 0; checkA : 2
 a → b
 a → c
 checkA(pa,c) → tt
 b → c if b ↓ x ∧ checkA(p,x) ↓ tt
```

유한 증인 `x=a, p=pa`:

```text
b ↓ a                        공통 후손 b, a→b
checkA(pa,a) → checkA(pa,c) → tt
```

증거 pa는 수정되지 않지만 계산 가능한 검사 인자 a가 다른 후손 c를 택한다. 두 조건은 동일 x=a를 공유해도 발화한다. b→c는 이 유도에서 자기 자신을 사용하지 않으므로 최소 유한 유도에서도 생긴다. 원본의 비합류가 숨는다.

이 타깃의 축약 관계는 `b→c`를 무조건 규칙으로 둔 계와 같다. 위 고정 치환이 모든 b 위치에서 사용 가능하고 다른 규칙은 동일하다. 그 무조건 계는 a,b를 c로 보내며 `checkA(pa,c)→tt`와의 문맥 겹침도 합쳐진다. 따라서 타깃 전체 YES가 기대된다. **실측 YES가 아니라 구체 반례의 논증**이다.

`ann(typeProof,term)`의 proof 태그만 신뢰하거나, `run(ann(P,X))→run(X)`로 태그를 지우는 안도 임의 대입 `ann(proofA,a)`를 막지 못한다. 구조적인 증거 검사라도 검사 대상 자체가 축약되면 위 반례가 재현된다.

## 2. 독립 제안: 불변 구문과 유한 유도 증거

원본 t를 축약 규칙이 없는 코드 Q(t)로 나타낸다. 원본 열린 변수는 `varS(n)`이며 n은 `iz/isu` 자연수 ID다. 원본 변수가 타깃의 자유 변수와 혼동되지 않는다. 같은 원본 변수는 같은 sort/ID 코드이고 서로 다른 ID는 끝까지 다르다.

데이터 기호는 구문 코드, ID, typing 증거, 축약 증거의 세부 생성자다. 모든 생성자는 **어떤 규칙의 lhs 머리도 아니고, 어떤 규칙의 rhs 머리도 아니다.** 보조 검사 rhs는 오직 tt, 실행 rhs는 오직 run이다. tt/run은 데이터 생성자와 분리한다.

핵심 규칙은 다음과 같다. `↓tt`는 여전히 JOIN이다. tt가 기약이므로 이 경우 유한 축약으로 tt에 도달하는 것과 같다.

```text
reach(rfl, X, X) → tt if wfKind(X) ↓ tt
reach(sn(P,Q,Z), X,Y) → tt
    if step(P,X,Z) ↓ tt ∧ reach(Q,Z,Y) ↓ tt
jcheck(jp(P,Q,Z), X,Y) → tt
    if reach(P,X,Z) ↓ tt ∧ reach(Q,Y,Z) ↓ tt
run(X) → run(Y) if step(P,X,Y) ↓ tt
```

`sn`은 첫 한 단계 P와 나머지 유한 경로 Q 및 중간 코드 Z를 담는다. `jp`는 두 경로가 **같은 Z**에 닿는 증거다. 대칭 일반 JOIN을 한쪽 방향 조건으로 바꾸지 않는다. 일반 원본 JOIN을 유한 두 경로 데이터로 표현한다. 증거의 크기는 무제한이지만 모든 개별 치환과 증거는 유한 항이다.

원본 규칙 `l→r if s1↓t1 ∧ ... ∧ sn↓tn`, 변수 `x1:S1,...,xm:Sm`에는 다음 스키마를 둔다.

```text
step(rr(X1,...,Xm,E1,...,Em,J1,...,Jn), Q(l), Q(r)) → tt
  if hasS1(E1,X1) ↓ tt ∧ ... ∧ hasSm(Em,Xm) ↓ tt
   ∧ jcheck(J1,Q(s1),Q(t1)) ↓ tt ∧ ...
   ∧ jcheck(Jn,Q(sn),Q(tn)) ↓ tt
   ∧ wfKind(Q(l)) ↓ tt ∧ wfKind(Q(r)) ↓ tt
```

Q는 원본 규칙 변수 xi를 동일 타깃 변수 Xi로 옮긴다. rr 안과 lhs/rhs/모든 조건의 Xi는 **한 번 정한 동일 코드 치환**을 공유한다. 추가 변수도 rr 필드에 들어가므로 typing 증거와 조건 증거, RHS가 같은 값을 쓴다. 반복 변수를 서로 다른 변수가 되도록 복제하지 않는다.

실제 작은 파일은 typing 증거 Ei를 생략하고 불변 코드의 `isA(X)`로 검사하는 간소화 버전이다. Ei를 명시할 경우 정확한 정적 증거 검사는 아래처럼 가능하다.

```text
hasA(tc,qc) → tt
hasA(tvA(I),varA(I)) → tt if idok(I) ↓ tt
hasVal(ta,qa) → tt
hasVal(tb,qb) → tt
hasVal(tc,qc) → tt
hasVal(tvA(I),varA(I)) → tt if idok(I) ↓ tt
hasVal(tvV(I),varV(I)) → tt if idok(I) ↓ tt
```

일반 f:S1...Sn→S0 선언에는, S0≤S인 각각의 S에 대해 다음 유한 스키마를 둔다.

```text
hasS(tf(P1,...,Pn),qf(X1,...,Xn)) → tt
  if hasS1(P1,X1) ↓ tt ∧ ... ∧ hasSn(Pn,Xn) ↓ tt
```

원본 변수 증거는 ID를 코드와 비선형으로 공유하며 해당 선언 sort의 모든 상위 sort만 허용한다. `hasA(tc,qa)` 같은 증거/코드 불일치에는 규칙이 없다. qa가 계산해서 qc가 되는 일도 없다. typing 증거는 원본 term에 대한 문법적 유도이며 원본 계산과 독립적이다.

## 3. 정확한 작은 쌍

파일:

- `proof-split-narrow-negative.ari/.cops`
- `proof-split-wide-positive.ari/.cops`

각 16규칙, 동일한 21개 기호 선언과 arity다. ARI는 `(format CTRS join)`, COPS는 `(CONDITIONTYPE JOIN)`이다. 두 파일의 차이는 조건 하나 `isA(x)↓tt` 대 `wf(x)↓tt`다. 원본에서도 조건 변수의 선언 sort 하나만 A→Val로 바꾼다.

음성 원본은 §1과 같다. 양성 원본:

```text
A < Val; a,b:Val; c:A
 a → b
 a → c
 b → c if b ↓ x:Val
```

양성에서는 x=b, 공통 후손 b로 조건이 유한하게 성립한다. 전체 원본은 상수 a,b를 c로 보내며 열린 변수는 기약이므로 YES다. 이 작은 서명은 함수 문맥이 없는 단일-kind 상수 서명이다. 임의 kind 문맥이 있는 일반 서명으로 성공을 확대하지 않는다.

두 타깃의 공통 선언:

```text
tt,iz,qa,qb,qc,rab,rac,rfl : 0
isu,idok,varA,varV,wf,isA,run : 1
rbc : 2
sn,jp,step,reach,jcheck : 3
```

정확한 공통 규칙:

```text
idok(iz) → tt
idok(isu(i)) → tt if idok(i) ↓ tt
wf(qa) → tt
wf(qb) → tt
wf(qc) → tt
wf(varA(i)) → tt if idok(i) ↓ tt
wf(varV(i)) → tt if idok(i) ↓ tt
isA(qc) → tt
isA(varA(i)) → tt if idok(i) ↓ tt
step(rab,qa,qb) → tt
step(rac,qa,qc) → tt
step(rbc(x,j),qb,qc) → tt if isA(x) ↓ tt ∧ jcheck(j,qb,x) ↓ tt
reach(rfl,x,x) → tt if wf(x) ↓ tt
reach(sn(p,q,z),x,y) → tt if step(p,x,z) ↓ tt ∧ reach(q,z,y) ↓ tt
jcheck(jp(p,q,z),x,y) → tt if reach(p,x,z) ↓ tt ∧ reach(q,y,z) ↓ tt
run(x) → run(y) if step(p,x,y) ↓ tt
```

양성은 위 12번째 규칙의 `isA(x)`만 `wf(x)`로 바꾼다. 이 상수 서명에서 wf가 받아들이는 모든 kind 항은 Val 항이기도 하다. 일반 서명에서는 wfKind를 좁은 sort 검사로 사용할 수 없다.

### 음성의 실제 포크와 불가능성

```text
run(qa) → run(qb)        p=rab
run(qa) → run(qc)        p=rac
```

run(qc)는 기약이다. run(qb)가 변하려면 유한 증거 `rbc(X,J)`가 성공해야 한다. isA 성공인 X는 qc 또는 varA(I)뿐이다.

- X=qc: J는 b에서 c로 가는 유한 경로를 필요로 한다. b에서 나가는 유일한 step 자체가 더 작은 증거 안에 같은 의무를 요구한다. 가장 작은 성공 증거가 있다고 가정하면 더 작은 성공 증거가 생겨 모순이다.
- X=varA(I): 열린 변수 코드에서 가능한 경로는 reflexivity뿐이다. b의 어떠한 step도 varA(I)를 결과로 내지 않는다.

따라서 run(qb),run(qc)는 서로 다른 기약 후손이며 타깃 전체 기대 NO다. 자기 조건을 무한히 순환적으로 가정하지 않았다.

### 양성의 실제 유한 증인

```text
reach(rfl,qb,qb) → tt                    wf(qb)→tt
jcheck(jp(rfl,rfl,qb),qb,qb) → tt
step(rbc(qb,jp(rfl,rfl,qb)),qb,qc) → tt   wf(qb)→tt
run(qb) → run(qc)
```

따라서 run(qa)의 두 분기는 run(qc)에서 합쳐진다. run(qc)는 기약이다. 전체 타깃 YES의 논증은 §5의 활성 영역 분해를 이 상수 계에 적용한다. 외부 미실행이며 부모 세션에서만 제출한다.

## 4. 임의 대입과 증거/계산 불일치 공격

| 공격 | 거부 근거 |
|---|---|
| 좁은 x=qa | isA(qa)에는 규칙이 없고 qa는 불변 |
| x=tt | tt는 A 코드가 아니고 기약 |
| x=isA(qc) | 내부 검사 후 tt가 되어도 A 코드가 아님 |
| x=run(qa) | run(qb)/run(qc)가 되어도 run 머리가 유지되어 A 코드가 아님 |
| x=varA(tt) | idok(tt) 불가능 |
| x=varA(idok(iz)) | 내부 계산 후 varA(tt), ID 실패 |
| J=run(qa) 또는 J=tt | 증거 생성자 rfl/sn/jp/rab/...로 바뀌지 않음 |
| x=qc, J=jp(rfl,rfl,qb) | reach(rfl,qc,qb)는 두 코드가 달라 lhs에 맞지 않음 |
| reach(rfl,varA(iz),varA(isu(iz))) | 동일 x 반복 출현이 다른 ID를 거부 |
| 명시적 증거 hasA(tc,qa) | qc/qa 불일치, 코드 불변 |
| 명시적 증거 hasA(tvA(iz),varA(isu(iz))) | 증거와 코드의 같은 ID를 비선형으로 강제 |

보조 기호를 정적 데이터로 받아들이는 escape가 없어야 한다. 코드/ID/증거 생성자가 rhs 머리에 나타나지 않는다는 조건이 핵심이다. `extract(ann(P,Q))→Q`처럼 코드 자체를 산출하는 규칙을 추가하면 이 역순수성 근거는 깨진다.

## 5. 핵심 불변식과 새 JOIN 복호화

**I1 역순수성.** 순수한 코드·ID·증거 데이터 D에 대해 임의 타깃 항 T가 T→*D이면 T=D다. 규칙 rhs의 머리는 tt/run뿐이고 둘 다 데이터 문법에 속하지 않는다. 문맥 축약에 대해서도 각 자식에 같은 논증을 귀납한다. 단순히 순수 항에서 시작한 후손만 검사하는 것보다 강하며, 혼합 대입이 검사를 나중에 통과하는 것을 차단한다.

**I2 성공 검사 순수성.** idok/wf/isA/명시적 hasS/step/reach/jcheck가 tt까지 축약되면 해당 입력은 처음부터 정확한 순수 데이터다. 작은 계에서는 ID 구조 및 증거 생성자의 엄격한 부분항으로 귀납한다. 일반 계에서도 모든 proof 필드를 실제로 검사해야 한다. 검사하지 않는 증거 필드를 허용하면 이 강한 형태를 주장할 수 없다.

**I3 유한 유도 대응.** step/reach/jcheck 성공 증거는 원본 한 단계/유한 경로/대칭 JOIN 증거를 복호화한다. 역방향으로 모든 유한 원본 유도는 유한 proof 생성자 항으로 옮긴다. step의 원본 조건 유도는 rule proof 안 J 필드의 엄격한 부분항이므로 자기 조건의 순환 정당화가 불가능하다. 원본의 같은 변수는 동일 코드 치환 한 개로 고정된다.

**I4 실행 후손 폐쇄.** 순수 `run(Q(t))`에는 데이터 내부 redex가 없다. 실행 가능한 root는 `step(P,Q(t),Y)` 성공일 때뿐이고 I2/I3에 의해 Y=Q(u), t→u다. 따라서 모든 후손은 `run(Q(t_i))`다.

**새 JOIN.** 타깃에서 `run(Q(s))→*W←*run(Q(t))`이면 I4에 의해 W는 정확히 `run(Q(u))`다. 두 경로를 I3으로 복호화하면 s→*u←*t다. 타깃의 증거/보조 항을 W로 택해 원본 JOIN을 숨길 수 없다. 반대로 원본 JOIN은 proof 증거를 통해 모의한다.

**전체 타깃 합류성.** 순수 run 영역에서의 관계 동치와 임의 혼합 타깃 항 전체의 합류성은 별도 주장이다. I1/I2가 일반 스키마 전체에서 성립한다는 전제 아래 다음 분해가 가능해 보인다.

1. 성공 검사 redex의 모든 인자는 불변 데이터여서 내부 redex가 없고, 결과는 언제나 tt다.
2. 실행 redex의 인자는 순수 코드여서 내부 redex가 없고, 결과도 순수 run이다.
3. 두 redex는 서로 다른 위치이면 겹치지 않는다. 더 바깥의 실패 검사가 안쪽 계산 뒤 새로 성공할 수는 I1/I2 때문에 없다.
4. 임의 유한 타깃 항은 고정된 외부 문맥 안의 유한한 독립 run/검사 활성 영역들로 분해된다. 각 run 영역의 원본 합류성과 검사의 공통 결과 tt를 조합하면 전체 finite fork를 합친다.

이는 종료성을 가정한 Newman 논증이 아니다. 원본이 비종료여도 각 유한 fork의 합류를 영역별로 사용한다. 작은 상수 쌍에서는 검사가 성공할 수 있는 입력을 완전히 열거할 수 있어 이 논증을 직접 적용할 수 있다. 일반 문법·다중 kind·전체 rule schema에서 활성 영역의 불변 분해를 빠짐없이 형식화하는 일은 남아 있다. **일반 전체 YES↔원본 YES 정리는 여기서 인증된 결론으로 주장하지 않는다.**

## 6. 일반 문맥·kind·열린 항 처리

함수 문맥을 frozen 코드 내부의 rewrite로 처리하면 안 된다. 원본 f의 각 인자 위치 i마다 다음과 같은 문맥 유도 증거를 추가한다.

```text
step(ctx_f_i(P), qf(X1,...,Xi,...,Xn), qf(X1,...,Yi,...,Xn)) → tt
  if step(P,Xi,Yi) ↓ tt
   ∧ 각 다른 Xj의 해당 kind 검사 ↓ tt
```

필요한 X/Y kind 검사도 명시한다. 다른 형식 인자의 **sort**를 요구하면 kind-only 문맥을 잃으므로 반드시 선언 domain의 kind를 검사한다. 모든 qf arity는 원본과 같다. 상위 문맥/안쪽 문맥 경로를 모두 표현하며 innermost를 강제하지 않는다.

정적 hasS는 현재 코드의 문법을 검사한다. 과거 시작 항에 붙인 증거를 계산 후 재사용하지 않는다. 한 source context step 뒤에는 run 안 전체 코드가 Q(t)에서 Q(u)로 바뀌므로 이후 sort 검사는 Q(u)에 대해 새 증거를 요구한다.

공통 cat/cons 사례에서 `cons(a,cat(cons(b,nil),nil))`는 처음부터 List 증거가 없지만 kind 증거는 있다. 내부 cat의 두 source 단계는 문맥 proof로 허용되며, 최종 `cons(a,cons(b,nil))`에야 List 증거가 생긴다. `cat(a,nil)→a`는 원본 root rule의 코드 패턴에 맞지 않는다. `cons(a,cat(a,nil))`는 kind로 허용되지만 List 증거는 끝까지 없다. 최신 기대값 교정을 따라 전체 cat/cons 계의 NO를 유지해야 한다.

좁은 바인더 양성의 b↓c는 b→d←c의 두 경로를 jp 안에 담는다. b→*c가 없어도 허용한다. 동일 x 코드를 모든 후속 h(x) 조건과 RHS에 사용한다. 반복 변수 pair(x,x)는 Q(pair)의 두 위치에 같은 X가 나타난다. 열린 빈 sort S도 `varS(iz)`가 존재하며 ground S 항의 존재를 가정하지 않는다. `f(Z:S)→a,b`는 해당 코드와 f 문맥/규칙 proof로 포크를 유지한다.

위 문맥 예시는 일반 스키마의 요구사항과 예상 대응을 적은 것이다. 이번 새 16-rule 파일에 cat/p/h/f까지 구현하거나 도구로 검증했다는 뜻이 아니다.

## 7. 명시적 전제와 미증명 의무

지원 대상으로 삼은 전제는 유한 order-sorted 서명, subsort 포함 관계, 각 기호 고유 arity와 과적재 부재, source 변수의 선언 sort 고정, 유한 조건 유도, 일반 JOIN, 모든 kind 위치의 문맥 축약이다. AC/동치류·속성·owise·정규전략·타깃 rewriting modulo 이론은 다루지 않았다. 다중 kind는 코드/has/wf와 context proof를 kind별로 분리해야 하며 실제 생성기를 만들지 않았다.

남은 의무:

- 일반 type/kind proof schema의 정확성과 모든 proof/data 필드 검증을 완전하게 정의할 것.
- source 조건 유도와 proof 검사 유도의 양방향 대응을 상호 귀납으로 형식화할 것.
- 임의 보조 항·혼합 항 전체에서 I1/I2와 활성 영역 분해를 형식화할 것.
- 비선형 원본 규칙, 조건/RHS에만 있는 추가 변수, 임의 유한 열린 변수 ID를 빠짐없이 취급할 것.
- CONFident가 generic extra-variable run 규칙과 proof 재귀가 있는 작은 쌍을 실제 수용·판정하는지 주 세션에서 확인할 것. 도구 MAYBE는 반례가 아니다.
- 유도 증거를 무제한으로 열거하는 타깃은 이론적으로 정확해도 자동 합류 증명에는 매우 어려울 수 있다. 실용 exporter로 채택할 근거는 아직 없다.

최신 README의 frozen 원본 코드/run 분리와 개념적 공통점이 있다. 이 연구의 추가점은 원본 조건 JOIN을 runtime run 간 JOIN으로 재귀 호출하지 않고, **유한 두 경로 증거를 전달해 검사**한다는 점이다. 다른 agent 후보는 읽지 않아 그들과 중복 여부는 미확인이다.

## 파일 보존 및 검증 기록

네 개의 새 입력과 이 보고서만 B에 작성했다. 기존 제품·원본 근거·기본 체크아웃·git 상태는 수정하지 않았다. 처음 만든 16-rule 쌍을 명시적 typing 증거 필드가 있는 21-rule 쌍으로 덮어쓰려던 후속 작업은 자동 승인 검토가 기존 파일 보존 지시를 이유로 거절했다. 덮어쓰기/우회는 하지 않았고 그 확장은 §2의 수학적 스키마로만 남겼다. 네 실제 입력은 최초 16-rule 버전이다.

외부 실행 결과는 없다. ARI/COPS의 문법 변환은 동일한 생성 데이터에서 작성했으며, 독립 파서 대조/웹 수용 검증은 아직 수행하지 않았다. 작은 계의 주장에 필요한 축약과 불가능성 증인은 §3에 명시했다.
