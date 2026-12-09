# E 독립 제안: 불변 코드 + 가역 zipper 문맥

2026-11-29 KST. 다른 신규 agent 보고서를 읽기 전에 작성했다. 지정 공통 계약,
인계 계획, 기존 자체 웹 README/results/validation/expectation-corrections를 읽었다.
제품·checker 구현이 아니며, 이 디렉터리의 합성 입력과 논증만 추가했다.

결론: **kind 문맥 이동은 sort 검사를 거치지 않는 가역 zipper로 표현할 수 있다.**
원본 코드는 축약되지 않고 `at(문맥,코드)`만 원본 축약을 수행한다. 순수 시작 항의
후손 전체에 대한 복호화가 가능하므로, 두 zipper가 다른 위치에서 만나는 새 JOIN도
원본 공통 후손으로 읽을 수 있다. 작은 무조건·ground 규칙 쌍을 제출 가능하게
구체화했다. 일반 조건·sort 바인더 확장의 전체 타깃 합류 정리는 아직 없다.

## 1. 최소 원본: sort 소실·회복과 두 문맥 순서

단일 kind `[V]`, 과적재 없음, 고유 arity인 유한 서명이다.

```text
sort A, B, V; A < V; B < V; A와 B는 비교 불가
 a : A       b : B       p,q : V
 f : V -> V  g : A -> A  h : B -> A  k : A -> A

 g(a)    -> b
 h(b)    -> a
 f(g(a)) -> p
 f(b)    -> q
```

모든 원본 규칙 lhs는 정적 sort를 가진다. `g(a)->b`는 kind는 보존하지만 A sort를
보존하지 않는 허용된 kind RHS다. kind 적합 항의 모든 위치를 축약한다.
음성 원본은 위 네 규칙이다. 양성에는 **`p->q` 한 규칙만** 더한다.
원본 규칙에 변수가 없다는 제한을 숨기지 않는다. 원본 항과 문맥은 열린 항도 포함한다.

확인할 실제 규칙 인스턴스 경로는 다음과 같다. 아래는 손으로 쓴 유한 유도이며
외부 도구 실측으로 표기하지 않는다.

```text
소실: k(g(a)) : A -> k(b) : [V] (sort 없음, 기약)
회복: h(g(a)) : [V] (sort 없음) -> h(b) : A -> a : A

                    /-> p
 f(g(a)) ----------<
                    \-> f(b) -> q
```

음성의 p,q는 서로 다른 기약 상수이므로 원본 NO다. 양성에서는 p->q로 JOIN한다.
원본 양성 전체는 terminating이다(모든 g/h/f 규칙은 크기를 줄이고 p->q는 상수
우선순위 p>q로 내린다). 유일한 비자명한 ground overlap은 `f(g(a))`의 바깥 규칙과
안쪽 `g(a)`이고 위 p/q JOIN으로 닫힌다. 따라서 임의의 kind 문맥·열린 항을
포함하여 원본 양성은 YES다. `k(b)`를 sort 있는 항으로 승인하는 규칙은 없다.

## 2. 정확한 번역과 작은 ARI/COPS 쌍

원본 생성자 f,g,h,k,a,b,p,q의 얼린 코드가 qf,qg,qh,qk,qa,qb,qp,qq다.
그 기호를 root로 하는 타깃 rewrite 규칙은 **없다**. 원본 열린 변수는 이 ground
규칙 전용 예에서 동일한 타깃 열린 변수로 주입한다. 서로 다른 변수는 서로 다르다.

시작은 `Q0(t)=at(hole,Q(t))`다. 문맥 frame ff/fg/fh/fk는 unary이고, 가장 안쪽
frame이 바깥쪽에 놓인다. 예를 들어 `at(fg(fh(hole)),qa)`는 `h(g(a))`다.

```text
at(C,qf(X)) <-> at(ff(C),X)
at(C,qg(X)) <-> at(fg(C),X)
at(C,qh(X)) <-> at(fh(C),X)
at(C,qk(X)) <-> at(fk(C),X)

at(C,qg(qa))       -> at(C,qb)
at(C,qh(qb))      -> at(C,qa)
at(C,qf(qg(qa)))   -> at(C,qp)
at(C,qf(qb))       -> at(C,qq)
```

`<->` 하나는 실제 입력에서 두 방향 규칙 두 개다. 양성만 `at(C,qp)->at(C,qq)`를
추가한다. `.ari`는 `(format CTRS join)`, `.cops`는 `(CONDITIONTYPE JOIN)`이며,
각각 음성 12개/양성 13개 규칙이다. 이 작은 대조에는 조건이 없으므로 JOIN을 다른
조건 의미로 바꿀 여지가 없다. 아래 일반 조건 확장에서는 대칭 JOIN을 그대로 쓴다.

- `zipper-negative.ari`, `zipper-negative.cops`: 원본 NO, 타깃 **NO**.
- `zipper-positive.ari`, `zipper-positive.cops`: 원본 YES, 타깃 **YES 예상**.
  이 마지막 값은 외부 실측이 아니다. 임의 혼합 항을 포함하는 전체 타깃 정리는
  아래 §6의 별도 의무이며 예상 판정의 강도를 제한한다.

양쪽 문맥 순서와 복호화 불변식은 정확한 입력 규칙으로 다음처럼 드러난다.

```text
at(hole,qf(qg(qa))) -> at(hole,qp)                   (바깥 축약)
at(hole,qf(qg(qa))) -> at(ff(hole),qg(qa))           (내려가기)
                     -> at(ff(hole),qb)             (안쪽 축약)
                     -> at(hole,qf(qb))
                     -> at(hole,qq)
```

음성의 `at(hole,qp)`와 `at(hole,qq)`는 타깃에서도 기약이다. 따라서 원본 음성
peak가 administrative JOIN에 가려지지 않는 **실제 유한 반례**다.
양성에는 `at(hole,qp)->at(hole,qq)`가 있어 위 두 후손이 JOIN한다.

```text
at(hole,qk(qg(qa))) -> at(fk(hole),qg(qa))
                     -> at(fk(hole),qb) -> at(hole,qk(qb))
at(hole,qh(qg(qa))) -> at(fh(hole),qg(qa))
                     -> at(fh(hole),qb) -> at(hole,qh(qb))
                     -> at(hole,qa)
```

문맥 이동은 정적 sort에 의해 차단되지 않는다. 최종 qk(qb)는 여전히 kind 코드지만
sort A 코드는 아니고, qh(qb)는 선언에 의해 sort A로 회복된다.

## 3. 새 공통 후손 복호화

잘 형성된 순수 영역 W는 `at(C,Q(t))`다. C는 hole 및 frame만으로 구성하고,
t는 원본 kind 항이며 원본 열린 변수도 허용한다. 복호화 D는 아래와 같다.

```text
plug(hole,t)=t
plug(ff(C),t)=plug(C,f(t))       (g,h,k도 동일)
D(at(C,Q(t)))=plug(C,t)
```

이 작은 입력에서는 W에서의 모든 타깃 후손이 W다. 내려가기·올라가기는 D를
보존하고, 네 실제 축약은 D에서 정확히 원본의 한 문맥 단계다. RHS에 새 변수나
보조 기호가 없으며, C는 한 번만 보존된다. 모든 원본 문맥 단계는 필요한 만큼
내려가서 root 축약을 하고 올라오면 모의된다. 안쪽을 먼저 끝낼 의무는 없다.

따라서 순수 시작 양쪽이 임의의 동일 타깃 후손 z에서 JOIN하면, z가 어느 focus에
있더라도 D(z)는 원본 양쪽의 공통 후손이다. 같은 원본 항을 여러 zipper 위치로
표현하는 행정 동치는 **새 원본 JOIN을 만들지 않는다**. 원본 축약이 없는데
행정 순환만 무한히 도는 경로는 가능하나, JOIN 정의는 유한 경로의 존재이므로
이를 자기 조건을 정당화하는 근거로 쓸 수 없다.

이로부터 이 ground 규칙 서명에는 `전체 타깃 CR => 원본 CR`을 주장할 수 있다.
역방향 `원본 CR => 임의 혼합 항 포함 전체 타깃 CR`은 같은 명제가 아니다.
§6에서 추가 의무로 분리한다. 비합류 음성의 반례는 그 역방향에 의존하지 않는다.

## 4. 일반 원본 조건·바인더로 확장할 정확한 규칙 schema

아래는 작은 제출 쌍의 구현 완료 주장이 아니라 연구 대상 schema다. 단일 kind,
과적재 없음, 정적 typing 술어가 선언 기반으로 정확하다는 전제를 둔다.
변수 x:S는 축약되지 않는 코드 X 하나로 치환하고 모든 출현에서 공유한다.
원본 열린 변수는 `varS(ID)`처럼 서로 다른 불변 코드로 주입하며 ID 검사를 둔다.

```text
l -> r if s1↓t1, ..., sn↓tn       (원본)

at(C,Q(l)) -> at(C,Q(r))
  if isS1(X1)↓tt, ..., isSm(Xm)↓tt,
     at(hole,Q(s1))↓at(hole,Q(t1)), ...,
     at(hole,Q(sn))↓at(hole,Q(tn))  (타깃)
```

정적 술어는 Qf의 선언 구조와 varS(ID)만 검사하고, 성공 RHS는 tt뿐이다.
원본 코드 Qf를 반환하는 보조 계산(plug 함수 등)은 **추가하지 않는다**. 문맥
재조립은 위 가역 at 규칙에서만 이루어진다. Qf는 항상 불변이므로 정적 sort
검사와 실행 JOIN이 서로 다른 후손을 골라 split-witness를 우회할 수 없다.

n-ary f의 i번째 frame은 나머지 형제의 순수 코드와 C를 저장한다.

```text
at(C,Qf(A1,...,Xi,...,An))
  <-> at(frame_f_i(C,A1,...,A{i-1},A{i+1},...,An),Xi)
```

frame은 인자의 **sort** 제약으로 이동을 막지 않는다. 단일 kind에서는 모든
Q kind 문맥을 허용한다. 다중 kind를 지원하려면 hole kind와 연산자의 kind 서명을
검사하는 별도 구조가 필요하다. sort 회복 전 List 검사는 실패해야 하며,
회복 후 현재 Q 코드에서 새 정적 검사를 할 때만 성공해야 한다.

공통 split의 x=a는 불변 qa의 `isA(qa)`가 실패한다. x=c와 열린 varA(ID)만
정적 A 검사에 들어가고, 실제 b↓x는 at 상태들의 JOIN으로 따로 검사한다.
p(z:B)->z에서 `p(d)`, `p(Z:B)`는 같은 코드 RHS로만 허용된다. c:A,
varA(ID), tt, isB(qd), at(hole,qd), varB(tt)는 isB에서 성공해서는 안 된다.
반복 변수의 모든 Q 출현은 동일 X이므로 pair(d,e)와 pair(X,X)의 서로 다른
X 선택을 금지한다. 정확성은 정적 술어·조건 유도의 상호 귀납을 요구한다.

## 5. cat/cons 기존 kind NO와의 일관성

과거 kind-positive의 expected YES는 정정 대상이며 실제 원본은 NO다. 이 제안은
그 원본을 YES로 바꾸지 않는다. 공통 반례의 두 기약 후손

```text
cat(cons(cons(a,b),nil),nil)
cons(cons(a,b),nil)
```

을 Q 코드에 넣은 at(hole,...) 역시 이동만으로 서로 합쳐질 수 없다. D 불변식이
성립하는 일반 확장에서는 합쳐지면 원본도 JOIN해야 하므로 이 반례를 숨길 수 없다.
`cons(a,cat(cons(b,nil),nil))`의 회복 단계와 `cons(a,cat(a,nil))`의 실패를 둘 다
허용/차단하는 것은 별도 속성 probe이고 전체 CR YES의 증거가 아니다.
기존 자체 웹 kind 전체 MAYBE도 이 제안의 실측으로 재사용하지 않는다.

## 6. 미증명 의무·공격면·도구 상태

현재 네 파일은 **외부 미실행**이다. 자체 웹은 주 세션 독점이며 요청하지 않았다.
자체 evaluator/checker를 만들지 않았다. 위 경로는 정확한 규칙 인스턴스를 나열한
직접 증인이다. 부모가 이 쌍을 기존 120초 직렬 큐에 넣을 수 있다.

일반 성공 후보로 올리기 전에 남은 의무는 다음과 같다.

1. isS 성공이 원래 정적 S 코드와 동치이며, helper가 코드로 변하지 못함.
2. 임의의 순수 코드 치환에서 조건 규칙/원본 규칙의 최소 유한 유도 상호 귀납.
3. 추가 변수도 sort 가드 때문에 처음부터 순수 코드여야 함. helper가 들어간
   혼합 코드가 먼저 축약되어 성공하는 경로가 없다는 강한 순수성 증명.
4. n-ary 형제 코드 불변식 및 열린 varS(ID) identity·선언 sort 보존.
5. 전체 타깃 CR과 W의 CR을 구별. 작은 양성 전체 YES 예상의 근거는 행정 올라가기
   방향이 frame 수를 줄이는 정규화이고, source ground critical peak가 위 하나라는
   점이다. 하지만 frame 내부에 at가 들어간 임의 혼합 항과 모든 행정 peak를 포함한
   완전한 전체 CR 증명은 이 보고에서 완료하지 않았다. 외부 YES도 UNVERIFIED-TOOL이다.
6. 가역 이동은 의도적으로 비종료다. termination 기반 도구의 MAYBE는 의미 반례가
   아니지만, 그러한 MAYBE를 성공으로 세지 않는다. finite JOIN의 원래 의미를 유지한다.

기존 frozen step/정적 코드와 불변 코드는 중복된다. 독립 차이는 원본 한 단계를
`step(code,code)->tt`라는 판단 술어로 다시 구현하는 대신, **문맥 위치를 실제
재작성 상태로 옮기고 가역 이동의 복호화**로 새 JOIN을 제어한다는 것이다.
정적 sort와 kind 문맥을 분리하는 점은 기존 근거와 의도적으로 동일하다.

핵심 공격 목표는 W를 벗어나는 최초 순수 시작 후손, 서로 다른 D를 가진 행정 JOIN,
동일 변수의 두 ID로의 분열, isS가 at/helper가 섞인 코드를 승인하는 유한 유도다.
작은 무조건 쌍의 W 불변식과 일반 조건 확장의 의무를 혼동하지 않는다.
