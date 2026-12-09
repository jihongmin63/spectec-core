# D — 추가 바인더의 공유 치환 환경

작성: 2026-11-29 15:49 KST. 기준 HEAD `2b913d6c032afd066f09c42a76ef9a21396b4b58`.
독립 연구 1차 산출물이다. 다른 신규 agent의 보고서는 이 파일 작성 전에 읽지 않았다.
제품 구현, 새 검사기/시뮬레이터, 웹 제출, AProVE 실행, 커밋을 하지 않았다.

## 결론과 증거 수준

**공유 환경만으로는 split을 해결하지 못한다.** 필요한 것은 같은 환경 객체라는 표기보다
그 환경이 선택한 **원래의 정적 치환 항**을 바꾸지 않는다는 보장이다. 반면 각 JOIN의
평가 경로를 하나의 후손으로 강제하면 일반 JOIN 의미를 잃는다.

작은 성공 후보는 **유한한 정적 환경 토큰 + 같은 토큰의 결정적 조회**다. 이 제한에서는
후속 JOIN/RHS와 반복 변수에 동일 치환을 유지하면서 모든 kind 문맥을 그대로 쓸 수 있다.
6개 ARI/COPS 입력을 작성했다. 아래 YES/NO는 유한 규칙을 직접 분석한 기대 판정이며,
**이번 D 입력의 외부 실측은 없다.** 기존 자체 웹 결과를 D 입력의 측정값으로 재사용하지 않았다.
일반 재귀 sort·무한한 열린 치환의 해법은 아니다.

| 입력 | 원본 기대 | 타깃 전체 기대 | 바꾼 항목 |
|---|---|---|---|
| `env-split-negative` | NO | NO | 기준 음성 |
| `env-split-positive` | YES | YES | 무조건 `b→c` 한 규칙 추가 |
| `env-binder-positive` | YES | YES | 기준 양성 |
| `env-binder-negative` | NO | NO | `start→bad` 한 규칙 추가 |
| `env-repeated-blocked` | YES | YES | 기준 차단 |
| `env-repeated-enabled` | NO | NO | 조건의 e 한 출현을 d로 변경 |

ARI는 `(format CTRS join)`, COPS는 `(CONDITIONTYPE JOIN)`이다. 같은 이름의 두 파일은
서명 arity·규칙·변수 `rho`·조건 순서를 보존한다. 서비스는 주 세션만 호출한다.

## 1. 실패하는 공유 환경: mutable 값은 여전히 split된다

원본 선언과 규칙:

```text
A < Val; a,b:Val; c:A
 a → b
 a → c
 b → c if b ↓ x:A
```

A 항은 c와 열린 A 변수뿐이다. b는 최소 유한 유도에서 기약이다. b와 c 또는 열린
A 변수는 JOIN하지 않으므로 마지막 규칙은 발화하지 않는다. 따라서 a의 기약 후손 b,c로 NO다.

다음은 같은 `env(x)`를 membership, JOIN, 조회에 모두 쓰지만 틀린 타깃이다.
아래 기호 `env,isA,accept,value,tt`는 새 보조 기호다.

```text
isA(c) → tt
accept(env(X)) → tt if isA(X) ↓ tt
value(env(X)) → X
 a → b
 a → c
 b → c if accept(env(X)) ↓ tt ∧ b ↓ value(env(X))
```

추가 변수 X=a를 택하면 같은 환경 `env(a)`에 대하여:

```text
accept(env(a)) →* accept(env(c)) → tt     (a→c 사용)
value(env(a)) → a → b                    (a→b 사용)
b →* b ←* value(env(a))                  (공통 후손 b)
```

두 조건이 모두 더 작은 유도로 성립해 b→c가 발화한다. 원본 a의 비합류가 숨겨진다.
이 반례는 원래 a의 fork만 쓰고 새 generator를 넣지 않는다. **공유는 선택된 항의
출현을 공유할 뿐, 그 복사들의 축약 경로를 공유하지 않는다.** 이 실패 타깃 전체의
합류성은 D에서 측정/판정하지 않았고, 위 부당한 원본 영역 JOIN만으로 번역은 이미 탈락한다.

`env`를 하나의 추가 변수 E로 바꾸거나 조회를 memo 함수로 부르는 것만으로는 해결되지 않는다.
E가 `env(a)`로 치환되는 이상 동일하다. membership과 JOIN의 공통 후손을 하나로 묶는 것도
정답이 아니다. 정적 typing은 후손의 성질이 아니라 원래 치환 항의 선언 성질이다.

## 2. 작은 후보: 정적 환경을 유한 토큰으로 고정

### 정확한 합성 규칙

해당 규칙에서 성공 가능한 정적 치환들의 유한 집합을 **원본에서 별도로 증명**해
`Σr = {σ1,…,σk}`로 둔다. 각 σj에 새 nullary 토큰 `envj` 하나를 준다. 다른 원본/보조
규칙의 RHS는 `envj`를 생성하지 않는다. 조건의 각 변수와 RHS는 같은 환경 변수 rho를 조회한다.

```text
accept(envj) → tt
value_i(envj) → σj(x_i)

l → R(rho)
   if accept(rho) ↓ tt
   ∧ S1(rho) ↓ T1(rho) ∧ … ∧ Sn(rho) ↓ Tn(rho)
```

여기서 `R,Sj,Tj`는 원본 항의 각 xi 출현을 `value_i(rho)`로 바꾼 항이다. 원본 lhs
변수도 있는 일반 경우에는 이 단순 스키마만으로 충분하지 않다. lhs에서 얻은 치환과
rho의 대응 조건이 더 필요하다. **제출한 6개 파일의 번역 대상 규칙은 lhs가 상수**라서
그 의무가 없다. 원본 나머지 규칙은 ground 규칙으로 그대로 둔다.

이 토큰은 live 원본 항을 담는 `env(X)`와 다르다. `accept(rho)↓tt`가 성립하면 rho는
처음부터 승인된 envj 상수다. 토큰을 RHS로 만드는 규칙이 없고 상수 토큰 내부 위치도
없으므로, 서로 다른 후손으로 환경의 정체가 바뀔 수 없다. 조회 결과인 원본 항은
축약되어도 된다. 예컨대 `value(envc)→c→d`는 σ(x)=c라는 원래 선택을 바꾸지 않는다.

이 유한 입력에서는 `value(envc)→c`가 **원시 원본 데이터 c를 생성한다.** 따라서
일반 frozen 후보의 “보조 RHS가 원시 q 코드를 만들지 않는다”는 역방향 데이터 장벽을
이 입력에 그대로 적용할 수 없다. 여기서 장벽은 c가 아니라 **환경 토큰 envc/envd**다.
어떤 규칙도 envc/envd를 만들지 않으므로 accept의 역방향은 유지되며, 조회된 c/d의
원본 축약은 올바른 정적 치환을 사용한 평가다. 두 후보의 지원 전제와 증명을 분리한다.

유한 환경의 성공 가능성 증명 없이 ground 치환만 나열하면 ground-only 오역이다.
아래에서는 열린 A 변수 가지가 불가능한 이유도 각각 제시한다.

### split 쌍의 전체 규칙

`env-split-negative.{ari,cops}`는 다음 전체 타깃이다.

```text
accept(envc) → tt
value(envc) → c
 a → b
 a → c
 b → c if accept(rho) ↓ tt ∧ b ↓ value(rho)
```

원본은 1절의 원본이다. 열린 A 변수 Z는 기약이고 b의 가능한 후손 b,c 중 어느 것과도
같지 않다. 음성의 b→c가 처음 유도된다고 가정하면 더 작은 유도에서 b↓c가 필요하므로
모순이다. 따라서 열린 치환을 더해도 성공 가능한 추가 치환은 없다. 정적 후보 c는 유지하되
그 JOIN이 스스로를 정당화하지 않도록 일반 JOIN 조건 그대로 둔다.

음성 타깃에서도 b와 c는 기약이고 a→b,a→c이므로 NO다. 양성에는 원본과 타깃 모두
무조건 b→c 하나만 더한다. 그러면 a의 두 가지는 c에서 합쳐지고 조건 규칙은 중복 단계다.
`value(envc)`의 유일한 결과도 c다. 보조 규칙은 새 분기를 만들지 않는다.

### 좁은 바인더의 후속 JOIN·RHS

`env-binder-positive`의 원본 선언·전체 규칙:

```text
A < Val; b,start,ok:Val; c,d:A; h:A→Val
 b→d
 c→d
 h(c)→ok
 h(d)→ok
 start→x if b↓x:A ∧ h(x)↓ok
```

A 반환 연산자는 c,d뿐이다. 열린 A 변수 Z는 기약이어서 b의 후손 b,d와 JOIN하지 못한다.
따라서 성공 가능한 치환은 x=c,d로 완전히 덮인다. 타깃 전체는 다음과 같다.

```text
accept(envc)→tt             accept(envd)→tt
value(envc)→c               value(envd)→d
b→d                        c→d
h(c)→ok                    h(d)→ok
start→value(rho)
  if accept(rho)↓tt ∧ b↓value(rho) ∧ h(value(rho))↓ok
```

하나의 rho=envc를 모든 위치에 대입한 유한 증인:

```text
accept(envc)→tt
b→d ←c←value(envc)                       (첫 JOIN의 공통 후손 d)
h(value(envc))→h(c)→ok                   (둘째 JOIN의 공통 후손 ok)
start→value(envc)→c→d                    (RHS도 같은 envc)
```

rho=envd도 두 JOIN을 만족하고 `start→value(envd)→d`다. 특히 원본 b↓c이지만 b→*c는
불가능하다. 따라서 matching/oriented 조건으로 대체하지 않았다. 환경 토큰이 같아도
각 JOIN은 자기 공통 후손을 독립적으로 택한다. 이 독립성이 여기서는 올바르다.

양성의 기약 후손은 start의 경우 d, h(c)/h(d)의 경우 ok다. 음성에는 원본과 타깃 모두
`start→bad:Val` 하나만 추가한다. `start→*d`와 `start→bad`의 기약 후손 d,bad로 NO다.

### 반복 변수 쌍

`env-repeated-blocked` 원본:

```text
A < Val; d,e:A; start,bad,good:Val; pair:A A→Val
start→bad
start→good if pair(d,e)↓pair(x:A,x)
```

d,e 및 열린 A 변수는 기약이다. A 항은 d,e 또는 열린 A 변수뿐이다. x=d면 오른쪽은
pair(d,d), x=e면 pair(e,e), x=Z면 pair(Z,Z)다. 어느 것도 pair(d,e)와 같지 않다.
따라서 두 환경 envd,enve를 유지하고 열린 가지의 불가능성을 증명해 제외할 수 있다.

타깃 전체:

```text
accept(envd)→tt             accept(enve)→tt
value(envd)→d               value(enve)→e
start→bad
start→good if accept(rho)↓tt ∧ pair(d,e)↓pair(value(rho),value(rho))
```

`accept(rho)↓tt`는 rho를 envd 또는 enve로 제한한다. 전자의 두 조회는 모두 d, 후자의
두 조회는 모두 e로 귀결한다. 따라서 blocked는 start→bad만 허용해 YES다. enabled에서는
왼쪽 pair의 e 한 출현만 d로 바꾸고, rho=envd를 택한다.

```text
pair(value(envd),value(envd))→*pair(d,d)
start→bad             start→good
```

bad,good은 서로 다른 기약 상수이므로 NO다. 독립 a fork를 섞지 않았다.

**반복 변수 보존은 “모든 복사가 같은 후손이어야 한다”가 아니다.** 별도 서명에서
`a,d,e:A; a→d; a→e`라면 올바른 σ(x)=a에 대해 pair(a,a)→*pair(d,e)가 가능하다.
이는 원본 일반 JOIN이 실제 허용하는 것이다. 환경은 처음 선택한 항 a를 공유해야 하며,
평가 결과를 하나로 캐시해 서로 다른 복사의 합법적인 축약까지 금지하면 안 된다.

## 3. 왜 이 작은 쌍은 임의 문맥과 혼합 항에도 판정을 유지하는가

여기서는 accept 성공이 rho를 불변 환경 상수로 제한하므로 조건부 규칙의 실제 관계를
각 envj에 대하여 전개할 수 있다. split 음성은 최소 유한 유도상 b→c가 사라지고,
양성은 중복 b→c만 남는다. binder 양성은 start→value(envc),start→value(envd)가 남는다.
repeated blocked는 start→good이 사라지고 enabled에서는 그 단계가 남는다.
결과는 유한 **ground TRS**다. 이는 타깃에 임의의 보조 항을 대입해도 변하지 않는다.
어떤 규칙도 env 상수를 RHS로 만들지 않기 때문이다.

모든 효과적 ground 규칙은 양의 가중치로 엄격히 감소한다. binder의 예는
`w(start)=5, w(b)=w(c)=2, w(d)=w(ok)=w(tt)=w(envc)=w(envd)=1`,
`w(value(t))=2+w(t)`, `w(accept(t))=1+w(t)`, `w(h(t))=2+w(t)`다.
음성의 bad는 1로 둔다. 다른 두 쌍도 a/start에 충분히 큰 상수 가중치를 주면 동일하다.
조건 발화가 임의로 큰 rho를 생성하지 못하므로 이 감소 논증이 적용된다.

양성/blocked에서 남는 root peak는 split의 a→b/c, binder의 두 start 분기,
`h(c)→ok`와 안쪽 c→d뿐이며 위 증인이 모두 합친다. 환경/조회/accept의 ground lhs는
서로 겹치지 않는다. 반복 blocked에는 분기가 없다. 이 유한 ground TRS에 관한 종료·국소
peak 분석이 전체 타깃의 모든 열린 항과 임의 혼합 문맥에 대한 YES 기대의 근거다.
외부 도구 증명과 구분한다.

원본은 단일 kind, 고유 arity, 과적재/AC/owise 없음이다. h와 pair의 sort 없는 kind 항
안에서도 모든 위치의 문맥 축약을 허용한다. ground 규칙을 똑같이 문맥에 넣으므로
안쪽/바깥쪽 순서를 강제하지 않는다. 원본 열린 변수는 그대로 같은 타깃 변수를 쓰고,
어느 ground lhs에도 새로 매치하지 않는다. 빈 sort의 열린 lhs 규칙을 지우는 주장은 하지 않는다.

순수 원본 항에서 타깃 후손은 원본 기호와 `value(envj)`만 더한 형태다. envj를 조회값으로
행정 정규화하는 π를 취하면 `value(envj)→σj(x)`는 stutter이고, 나머지 타깃 단계는
원본 단계다. 타깃 공통 후손 u는 π(u)라는 원본 공통 후손을 준다. 반대로 원본 start의
각 단계는 `start→value(envj)→σj(x)`로 모의된다. accept/tt는 순수 원본 항의 RHS에 나타나지
않고 조건에서만 사용된다. **이 π 논증은 제출한 유한·상수 lhs 사례에 한정된다.**

## 4. 일반 번역으로 확대할 때 필요한 것

무한 sort에는 환경을 유한 토큰으로 모두 나열할 수 없다. 재귀 환경을 다음처럼 단순히
live 항으로 돌리면 1절 반례가 돌아온다. 대신 불변 코드 환경 Γ를 두는 후보는 가능하다.

```text
Γ = [x1↦X1, …, xn↦Xn]                (번역 시점의 한 치환 환경)
QΓ(f(t1,…,tk)) = qf(QΓ(t1),…,QΓ(tk))
QΓ(xi) = Xi                          (모든 조건·RHS에 같은 Xi)
Q(Z:S) = varS(idZ)                    (서로 다른 원본 변수는 다른 ID)

step(QΓ(l),QΓ(r))→tt
  if ∧i isSi(Xi)↓tt ∧ ∧j run(QΓ(sj))↓run(QΓ(tj))
run(QΓ(l))→run(QΓ(r))
  if ∧i isSi(Xi)↓tt ∧ ∧j run(QΓ(sj))↓run(QΓ(tj))
```

qf/varS/ID 생성자는 불변이고 원본 축약은 run/step에만 둔다. 보조 연산이 원시 q 코드를
결과로 만들지 않는다면 구조적 sort 검사 성공으로 Xi가 원래부터 순수한 정적 원본 코드임을
증명하기 쉽다. 이것은 충분조건 후보다. 결정적·합류적인 코드 생성 보조 연산을 별도로
검증하면 더 넓힐 여지는 있지만, 단순한 환경 공유만으로 그 성질을 얻지는 못한다.

문맥 규칙은 qf의 **모든 kind 적합 위치**에 있어야 하며 sort 승인 후에만 문맥 축약하도록
막으면 cat/cons의 kind 회복을 잃는다. root 규칙은 해당 변수의 정적 sort만 검사한다.
run/step의 조건과 원본 조건 유도는 유한 유도 높이로 상호 귀납해야 한다. step의 자기
JOIN을 순환적으로 발화시키는 coinductive 해석은 제외한다.

이 일반 스키마는 기존 frozen interpreter와 같은 계열이며 D만의 새 해결책이라고
주장하지 않는다. D의 차이는 모든 추가 바인더의 Γ를 명시하고, 환경 선택의 불변성과
각 조건 평가의 독립성을 구분한 점, 그리고 런타임 유한 환경 변형을 따로 만든 점이다.

### p·열린 identity·보조 대입

`A,B<Val` incomparable; `c:A,d:B,p:B→B; p(z:B)→z`에서는 B 항에
`p^n(d)`와 `p^n(Z:B)`가 있어 유한 토큰 후보를 그대로 적용할 수 없다.
원본 `p(Z:B)→Z`를 유지하려면 B 변수 코드는 같은 sort·같은 ID로 RHS까지 남아야 한다.
타깃의 raw 자유 변수 하나로 모든 sort를 대신하면 `p(c)` 및 `p(Z:A)` 대입을 막는
증명이 사라진다. ID에서 실제 타깃 자유 변수를 만들어내는 단순 projection 규칙도 없다.
이 때문에 일반화는 결국 varS(ID)와 frozen 실행 또는 동등한 장치를 요구한다.

특히 `tt,isB(d),run(d),varB(tt)`를 B 값으로 받아들이지 않으려면 ID 검사가
`z,s(z),…` 같은 순수 ID 문법에만 성공해야 한다. `varB(I)`라는 겉 tag 하나만 승인하면
`varB(tt)` 공격에 실패한다. 서로 다른 변수 ID를 합치는 규칙도 없어야 한다.
D 입력의 rho는 env 상수만 받아 이 공격면을 제한하지만, 이것이 일반 p 번역의 증명은 아니다.

### kind·양 문맥·빈 sort 경계

D의 유한 사례는 단일 kind의 임의 문맥을 유지한다. 일반 cat/cons에서 sort 없는 항을
검사 실패로 통째로 버리는 것은 허용되지 않는다. 공통 계약의 cat/cons 전체 계는 NO이며
과거 `kind-positive` 명칭의 YES 기대를 재사용하지 않는다. `g(a)→b; f(g(a))→p; f(b)→q`의
안쪽/바깥쪽 peak도 양쪽 모두 모의해야 한다. 빈 sort S라도 `f(Z:S)→a,b`는 열린 원본
항의 실제 peak이므로 ground 환경만 세어 삭제하면 안 된다. D는 이 경계들의 새 일반
입력을 만들거나 성공을 주장하지 않았다.

## 5. 남은 의무와 주 세션에 넘기는 항목

1. 외부 실행: D의 6개 작은 입력 중 필요한 쌍을 주 세션이 자체 웹에 직렬 제출한다.
   현재는 전부 미제출이며 UNVERIFIED-TOOL 결과조차 없다.
2. 범용 환경: 무한 재귀 sort·열린 변수·lhs 변수와 추가 변수의 공유를 한 코드 환경으로
   정식화해야 한다. 작은 유한 env 성공을 이 문제의 해결로 승격하지 않는다.
3. 전체 frozen 타깃의 합류성: 순수 run 후손 불변식/공통 후손 복호화와, 임의 혼합
   타깃 전체의 합류성은 다르다. 전체 YES→원본 YES 방향과 양방향 동치를 구분해야 한다.
4. 조회 최적화: 원시 코드를 생성하는 projection/instantiate 보조 규칙을 넣을 때는
   membership과 실행이 같은 원래 정적 코드로 정규화된다는 별도 증명이 필요하다.
5. 유한 환경의 확장 가능 범위: 이번 세 서명의 불가능한 열린 가지 증명을 일반
   reachability pruning 또는 충분완전성 주장으로 확대하지 않는다.

참조한 기존 자료는 AGENTS.md, 공통 계약, 인계 계획,
`2026-11-29-confident-ownweb-join/{README.md,results.md,validation.json,expectation-corrections.json}`다.
기존 실측에서 유한 직접 치환은 제한적 성공이고 전체 frozen p/kind/바인더 양성은 MAYBE였다는
경계를 유지한다. D 입력에 그 MAYBE를 결함이나 성공으로 덮어쓰지 않았다.


## 작성 후 문법 확인

2026-11-29 15:52 KST, 기존 `2026-11-29-confident-ownweb-join/probe.py`의
`convert`만 읽기 전용으로 재사용해 6개 ARI를 파싱하고 함수 arity·변수 수집·조건 변환을
거쳐 보존한 COPS 문자열과 **6/6 바이트 동일**함을 확인했다. `python3 -B`로 실행해
기존 경로에 pycache도 만들지 않았다. 이것은 문법 변환 확인이며 의미 검사/합류성 검사나
웹 입력 수용 실측이 아니다. 새 검사기 또는 시뮬레이터를 작성하지 않았다.
