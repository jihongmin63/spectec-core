# A — 불변 코드와 relational run: 역방향 JOIN 및 전체 타깃 합류성 증명 초안

2026-11-29 KST. 독립 합성 연구. 기준 작업트리 `/root/.codex/worktrees/fcd5/spectec-core`, 지정 HEAD `2b913d6c032afd066f09c42a76ef9a21396b4b58`.

## 결론과 근거 수준

**새 해석기 구조보다 기존 relational frozen 해석기의 강한 데이터 고정성이 핵심이다.** 아래 정확한 규칙 집합에서는 `u →* d`이고 d가 유효 코드/ID이면 처음부터 `u=d`이다. 이 보조정리와 유한 유도에 대한 상호 귀납을 이용하면 (i) 순수 run의 모든 후손, (ii) 타깃 JOIN에서 원본 JOIN으로의 복호화, (iii) 임의 혼합 타깃 항의 활성 위치 비중첩을 함께 논증할 수 있다. 단일 kind 등 아래 전제 안에서는 **원본 전체 kind 합류성 ⇔ 전체 무정렬 타깃 합류성**이라는 정리의 증명 초안을 제시한다.

이것은 새 웹 실측이나 기계 검증된 일반 정리가 아니다. 아래 작은 입력 4개는 문법·서명·ARI/COPS 동일성만 감사했으며 **외부 판정은 모두 NOT-RUN**이다. 일반 후보의 도구 성공 기준을 통과했다고 주장하지 않는다. 기존 p 전체 frozen의 MAYBE를 이번 수학적 논증으로 YES 실측으로 바꾸지 않는다.

독립 후보는 기존 `frozen-join-translation-experiments/experiment.py`의 **relational** 형식과 같은 계열이다. 차이는 새 의미 장치가 아니라, 전제를 명시한 전체 관계 증명과 작은 p 사례의 불필요한 정적 술어 제거이다. 기존 규칙별 specialized run/바인더 전개와 섞어 주장하지 않는다. 주 세션에서 같은 고정성 관찰을 전달받기 전에 1차 독립 후보와 증명 방향을 정했다. 교차 검토는 아직 받지 않았다.

## 1. 정확한 지원 전제

- 원본은 유한 서명, 유한 비순환 subsort 포함 관계, **하나의 연결 kind**를 가진다. 각 연산자에 고유 이름·arity·선언을 부여하며 과적재가 없다.
- 원본 항은 sort가 있는 항뿐 아니라 같은 kind의 임의 구문 트리와 열린 정렬 변수를 포함한다. 문맥 축약은 모든 연산자 인자 위치에 허용한다.
- 원본 규칙과 모든 조건/RHS의 schematic 변수마다 하나의 선언 sort가 있다. 타깃 root-step 규칙에 **모든 변수**의 정적 술어를 붙인다. 추가 변수, 조건 전용 변수, RHS 전용 변수도 빠뜨리지 않는다. 동일 변수는 모든 위치에 동일한 타깃 변수를 쓴다.
- 원본 JOIN은 대칭적인 공통 후손이고 조건 유도는 최소 유한 유도이다. 순환적으로 자기 조건을 가정하지 않는다. 소스/타깃 모두 AC, owise, 내장 이론, 전략, innermost 제한이 없다.
- q 생성자, `varS`, ID 생성자 `iz/isu` 및 보조 기호 `tt/idok/isS/kind/step/run`는 충돌하지 않는다. q/var/ID 머리에는 어떤 규칙도 없다.
- 전체 원본 선언과 subsort를 사용한다. slice 규칙을 쓰더라도 typing에 필요한 원본 서명을 잃지 않는다.
- 아래 정확한 relational 규칙만 있다. 보조 기호를 제거하거나 원본 코드로 되돌리는 다른 규칙을 추가하지 않는다. 본문 전체 타깃 정리는 임의의 다른 exporter에 자동 적용되지 않는다.

다중 kind·과적재·AC/owise·부분 서명은 이 보고서에서 해결하지 않는다.

## 2. 정확한 일반 합성 규칙

ID는 `N ::= iz | isu(N)`이다. 원본 열린 변수 `Z:S`는 서로 다른 `(S,N)` 쌍의 `varS(N)`로 옮긴다. 같은 원본 변수의 모든 출현에는 같은 코드를 쓴다. 이는 원본 열린 항을 타깃 ground 코드로 옮기는 것이며 ground-only 원본 의미로 바꾸는 것이 아니다. 유한 항마다 필요한 서로 다른 ID를 선택할 수 있다.

`Q(f(t1,...,tn))=qf(Q(t1),...,Q(tn))`. 규칙의 schematic 변수 x에 대해서는 `Q(x)=x`라는 타깃 메타변수를 사용한다. 원본 대상 항 안의 열린 변수 코드와 규칙 메타변수를 구분한다.

```text
idok(iz)      → tt
idok(isu(i))  → tt   if idok(i) ↓ tt

isS(varS(i))  → tt   if idok(i) ↓ tt
kind(varS(i)) → tt   if idok(i) ↓ tt

S < U:
  isU(x) → tt if isS(x) ↓ tt

f : S1 ... Sn → S:
  isS(qf(x1,...,xn)) → tt if isS1(x1) ↓ tt ∧ ... ∧ isSn(xn) ↓ tt
  kind(qf(x1,...,xn)) → tt if kind(x1) ↓ tt ∧ ... ∧ kind(xn) ↓ tt
```

0항 연산자는 조건이 없는 두 규칙을 준다. 모든 sort의 변수 코드를 둔다. `kind`는 연산자의 선언 input sort를 요구하지 않으므로 sort 없는 kind 구문도 표현한다.

원본 `l → r if s1↓t1 ∧ ... ∧ sm↓tm`의 모든 변수 `xj:Sj`에 대해:

```text
step(Q(l),Q(r)) → tt
  if isS1(x1) ↓ tt ∧ ... ∧ isSk(xk) ↓ tt
   ∧ run(Q(s1)) ↓ run(Q(t1)) ∧ ... ∧ run(Q(sm)) ↓ run(Q(tm))
```

연산자 f의 **모든** 인자 위치 i에 대해:

```text
step(qf(x1,...,xi,...,xn), qf(x1,...,yi,...,xn)) → tt
  if step(xi,yi) ↓ tt ∧ ∧{kind(xj) ↓ tt | j≠i}

run(x) → run(y) if step(x,y) ↓ tt
```

문맥의 다른 인자에는 `kind`만 요구한다. 선언상 input sort 가드로 바꾸면 kind 회복과 양 문맥 축약을 잃는다. `step`에 반사·추이 규칙은 없다. 반사·추이는 `run`의 0회 이상 경로가 담당한다. 자기 단계가 실제 원본 규칙으로 존재할 때만 그 step이 존재한다.

모든 JOIN은 그대로 JOIN이다. 특히 `step(x,y)↓tt`를 `run(x)↓run(y)`로 대체하지 않는다. 후자는 한 단계가 아니라 대칭 공통 후손이고 역방향 이동을 허용한다. 예를 들어 `a→b,a→c`에서 `run(b)↓run(a)`는 이미 성립한다. 이것을 `run(b)→run(a)`로 승격하는 일반 규칙은 원본 b/c의 비합류를 가릴 수 있다.

## 3. 고정성: 순수성보다 강한 보조정리

`C`는 원본 같은-kind 항의 유효 **ground 코드** 집합, `N`은 유효 ID 집합이다. C에는 `varS(N)`를 통한 열린 원본 항도 있다. 유효 코드의 부분항은 q/var/ID 생성자만 사용한다.

**고정성.** `u →* d`, `d ∈ C ∪ N`이면 `u=d`이고 경로는 비자명한 단계가 없다.

증명: 위 규칙의 RHS 머리는 항상 `tt` 또는 `run`이다. 이 머리는 유효 코드와 ID의 어느 위치에도 나타나지 않는다. 따라서 유효 데이터로 끝나는 마지막 비자명한 단계가 존재할 수 없다. 조건이 무엇을 증명했는지나 어떤 임의 치환을 썼는지와 무관한 구문적 논증이다. 반대로 유효 데이터 안에는 규칙 LHS 머리가 없어 모든 d는 기약이다.

따라서 `isB(d)`가 참으로 축약되는 등 어떤 보조 계산을 원본 코드 위치에 넣어도 그것이 사라져 유효 코드가 되지 않는다. `tt`도 코드가 아니다. `varB(tt)`나 `varB(isB(qd))`의 ID 자리에 놓인 오염 역시 유효 ID로 회복되지 않는다. 단순히 “순수 출발항의 후손은 순수”만 보이는 것과 다르다. 임의 혼합 항에서 뒤늦게 타입이 승인되는 경우까지 막는다.

## 4. 유한 유도 상호 귀납과 JOIN 역방향

아래를 타깃 조건 유도의 전체 유한 증명 트리 크기에 대한 상호 귀납으로 증명한다. 어떤 JOIN 조건을 정당화하는 양쪽 경로와 각 edge의 조건 유도는 해당 root 발화의 진부분 증명이다. 원본 조건을 먼저 가정하여 결론을 순환시키지 않는다.

1. `idok(u)↓tt` iff `u∈N`.
2. `kind(u)↓tt` iff `u=Q(s)∈C`.
3. `isS(u)↓tt` iff `u=Q(s)`이고 s가 **원래 선언에 의해 정적으로 S**이다.
4. `step(u,v)↓tt` iff `u=Q(s),v=Q(t)`이고 원본에서 한 단계 `s→t`이다.
5. `run(Q(s))→*w`이면 유일하게 `w=run(Q(t))`이고 `s→*t`이다. 반대 모의도 성립한다.

1–3의 성공 방향에서는 `tt`가 기약이므로 해당 query의 루트를 제거한 최종 root 규칙이 있어야 한다. 그 규칙의 더 작은 술어 유도에 귀납을 적용한다. 이 root 발화 전 인자에서 타깃 축약이 일어났다고 해도 최종 인자는 유효 데이터이므로 3절 고정성에 의해 원래 인자와 같다. 선언과 subsort 규칙은 정확히 정적 typing tree를 재현한다.

4의 root-step 경우 모든 schematic 변수의 정적 가드가 **하나의 공유된 원본 치환**을 복호화한다. 조건의 두 run 경로에는 더 작은 유도에 대한 5를 적용하여 같은 공통 후손의 원본 코드를 얻는다. 문맥-step 경우 더 작은 `step` 유도와 다른 인자의 kind 유도가 한 위치 원본 문맥 단계를 준다. 이 단계에서 선언 input sort를 요구하지 않는다. `step(u,v)↓tt`에 선행한 내부 축약 역시, 최종 u/v가 유효 코드임을 얻은 뒤 고정성으로 제거된다.

5는 유효 코드 내부에는 축약이 없어 `run` 루트만 움직인다는 사실을 사용한다. 그 루트 edge의 조건 `step(Q(s),y)↓tt`는 더 작은 유도이므로 4가 y의 순수성과 정확한 원본 한 단계를 동시에 준다. 유한 경로를 이어 붙인다.

역방향들은 원본 typing tree, 원본 조건 유도, 문맥 깊이에 대한 귀납으로 얻는다. 각 원본 조건의 유한 JOIN을 먼저 run 경로로 모의하고, 모든 sort 가드의 유한 증명을 붙이고, root-step/문맥-step 및 run 규칙을 적용한다.

따라서 정확히:

```text
run(Q(s)) ↓T run(Q(t))    ⇔    s ↓R t
```

타깃의 공통 후손 w는 양쪽 모두에서 `run(Q(u))`이다. Q의 주입성 때문에 서로 다른 원본 u를 같은 w로 잘못 식별하지 않는다. 조건의 추가·반복 변수는 첫 정적 가드에서 복호화한 하나의 치환으로 모든 조건/RHS에 공유된다. 원본 한 변수 코드의 서로 다른 출현이 **규칙 적용 이후** 서로 다른 위치에서 축약되는 것은 원본의 문맥 의미와 같다.

## 5. 전체 타깃 합류성은 별도 의무이며, 이 정확한 해석기에서는 전달 가능

4절만으로 이미 `CR(T) ⇒ CR(R)`을 얻는다. 원본 peak를 run으로 모의한 뒤 타깃 공통 후손을 복호화하면 된다. 원본의 모든 열린 항도 변수 ID 코드로 포함된다.

반대 방향은 순수 run 영역만 보는 것으로는 부족하다. 여기서는 3–4절이 임의 혼합 타깃 항의 실제 root 단계를 다음으로 완전히 분류한다.

```text
idok(N)               → tt
kind(Q(s))            → tt
isS(Q(s))             → tt   (s:S)
step(Q(s),Q(t))       → tt   (s→R t)
run(Q(s))             → run(Q(t))   (s→R t)
```

인자는 이 표의 데이터 형태여야 한다. 임의 타깃 자유 변수와 오염된 인자로 root 단계가 생길 수 없다. 예를 들어 `isB(run(Q(s)))`, `run(qp(step(Q(s),Q(t))))`의 바깥 root는 내부 run/query가 계산되어도 활성화되지 않는다. 그 인자가 유효 데이터로 바뀌려면 고정성에 의해 이미 유효 데이터여야 하는데 처음에 보조 머리가 있다.

활성 root의 모든 proper subterm은 기약 데이터이므로 두 활성 위치는 서로 중첩될 수 없다. query의 RHS `tt`와 run의 RHS `run(Q(t))`는 여전히 **보조 머리**이므로 위 조상을 새로 활성화하지 않는다. 새로운 축약은 기존 활성 run 위치에서 계속 일어나거나, 다른 독립 위치에서 일어날 뿐이다. 이 주장은 “현재 redex가 비중첩”에서 끝나지 않고 **후손에서도 위치 경계가 유지됨**을 사용한다.

임의 유한 타깃 항을 이런 활성 조각과 나머지 고정 skeleton으로 분해한다. query 조각은 유일한 결과 tt를 가진다. run 조각의 양쪽 후손은 원본 s의 두 후손을 담으며, `CR(R)`이면 각 조각을 같은 원본 u의 run 코드로 합칠 수 있다. 서로 떨어진 유한 위치의 경로를 같은 skeleton 안에 올리면 전체 타깃 peak도 합쳐진다. 타깃 항의 자유 변수와 임의 보조 기호 중첩은 고정 skeleton에 포함된다.

따라서 위 지원 계약과 정확한 규칙에 대한 증명 초안은 `CR(R) ⇔ CR(T)`이다. 여기서 R의 합류성은 **전체 kind 및 열린 항 영역**이다. 원본 well-sorted ground 영역만의 합류성으로 이 정리를 바꿀 수 없다.

## 6. 작은 제출 후보 1: 재귀 B와 열린 변수 p

정확한 원본 공통 선언:

```text
A < Val; B < Val; A,B incomparable
c : A
d,e : B
p : B → B
```

양성 규칙은 `p(z:B)→z` 하나다. 음성은 **`p(d)→e` 하나만** 추가한다. 원본 양성은 적법한 B 인자의 p 껍질을 지우는 계다. 같은 unary p 사슬에서 안쪽/바깥쪽 삭제는 같은 항으로 합쳐지고 p(c), p(Z:A), p(Z:Val)는 root에서 막힌다. 따라서 전체 kind·열린 항 영역에서 YES가 수학적 기대다. 음성은 `p(d)→d,e`의 서로 다른 기약 후손으로 NO다.

- [p-relational-positive.ari](p-relational-positive.ari) / [.cops](p-relational-positive.cops): 16규칙, 원본 YES / 타깃 수학적 기대 YES / 외부 NOT-RUN.
- [p-relational-negative.ari](p-relational-negative.ari) / [.cops](p-relational-negative.cops): 17규칙, 원본 NO / 타깃 수학적 기대 NO / 외부 NOT-RUN.

이 작은 타깃은 2절 relational 해석기의 **p 전용 수요 제한**이다. 원본 rule 변수의 sort는 B뿐이고 isB의 typing 의존도 B뿐이다. `isA/isVal`은 어떤 남은 조건에서도 참조되지 않으므로 내보내지 않았다. 모든 원본 생성자·세 sort의 변수 코드는 `kind` 규칙에 남겨 ARI/COPS의 전체 서명이 같도록 했다. `kind`가 이 unary 문맥에서 직접 사용되지 않아도 함부로 서명을 줄이지 않았다. 이는 임의 extra-variable CTRS에 일반 도달성 pruning을 적용했다는 주장이 아니다.

정확한 p 동작 부분은 다음이다. 정적/ID/kind 규칙은 실제 입력에 전부 있다.

```text
isB(qd) → tt; isB(qe) → tt
isB(varB(i)) → tt if idok(i)↓tt
isB(qp(x)) → tt if isB(x)↓tt
step(qp(x),x) → tt if isB(x)↓tt
step(qp(x),qp(y)) → tt if step(x,y)↓tt
run(x) → run(y) if step(x,y)↓tt
```

음성의 유일한 추가 규칙은 `step(qp(qd),qe)→tt`다. 실제 타깃 포크는 `run(qp(qd))→run(qd),run(qe)`다. 양 끝에는 성공할 step 규칙이 없고 코드 내부도 불변이므로 공통 후손이 없다.

열린 identity 정상 증인:

```text
idok(iz) → tt
isB(varB(iz)) → tt
step(qp(varB(iz)),varB(iz)) → tt
run(qp(varB(iz))) → run(varB(iz))
```

`step(qp(varB(iz)),varB(isu(iz)))`는 막힌다. erasure 규칙의 같은 x를 서로 다른 ID에 동시에 매칭할 수 없고 두 번째 context 규칙의 RHS는 qp 머리를 요구한다. `isB(qc)`, `isB(varA(iz))`, `isB(tt)`, `isB(isB(qd))`, `isB(run(qd))`, `isB(varB(tt))`도 성공할 수 없다. `kind(qp(qc))↓tt`는 참이지만 `step(qp(qc),qc)↓tt`는 거짓이다. kind 항 포함과 B 매칭을 구분한다.

## 7. 작은 제출 후보 2: ground 원소가 없는 sort의 전체 열린 peak

정확한 원본:

```text
S < Val; S 결과 연산자 없음
a,b : Val
f : S → Val
f(x:S) → a
f(x:S) → b
```

음성은 이 두 규칙뿐이다. 양성은 **`a→b` 하나만** 추가한다.

- [empty-open-negative.ari](empty-open-negative.ari) / [.cops](empty-open-negative.cops): 12규칙, 원본 NO / 타깃 수학적 기대 NO / 외부 NOT-RUN.
- [empty-open-positive.ari](empty-open-positive.ari) / [.cops](empty-open-positive.cops): 13규칙, 원본 YES / 타깃 수학적 기대 YES / 외부 NOT-RUN.

음성의 원본 증인은 `f(Z:S)→a,b`. 타깃은 다음 실제 유도다.

```text
isS(varS(iz)) → tt
step(qf(varS(iz)),qa) → tt
step(qf(varS(iz)),qb) → tt
run(qf(varS(iz))) → run(qa), run(qb)
```

qa/qb 코드와 그 run은 기약이다. ground S 생성자가 없어도 이 포크가 사라지지 않는다. 양성에서는 `step(qa,qb)→tt`와 `run(qa)→run(qb)`가 닫는다. 원본에서 S 항은 열린 S 변수뿐이다. 바깥 f의 인자가 S 변수이면 그 인자 안에 다른 redex가 없으므로 f의 두 root 규칙 외 새로운 nested root/inner peak가 없고, 떨어진 문맥 축약은 교환한다. 양성의 YES 기대는 이 전체 영역 논증에 근거한다.

## 8. 공통 경계 계약과의 대조

| 경계 | 이 초안에서 필요한 근거 |
|---|---|
| split-witness 음성/양성 | `isA(qa)`가 실패하고 qa는 어떤 코드 후손도 갖지 않는다. 기존 전역 가드의 x=a 공격이 불가능하다. `run(qb)↓run(qc)`를 자기 조건만으로 정당화할 수 없음은 4절 유한 귀납으로 보장한다. |
| 좁은 바인더의 후속 JOIN/RHS | 모든 x 출현에 한 코드가 대입된다. b↓c의 증인 d와 b→*c 불가능을 모두 보존한다. `run` JOIN을 oriented/matching으로 바꾸지 않는다. |
| 반복 변수 | `Q(pair(x,x))=qpair(x,x)`이다. 두 x에 서로 다른 최초 치환을 선택하지 않는다. 그 뒤 두 위치의 독립 문맥 축약은 원본도 허용한다. |
| p sort/ID/보조 대입 | 6절에 실제 허용 유도와 각 거부 근거를 제시했다. |
| cat/cons kind | 문맥은 sort 대신 kind를 요구하므로 회복과 실패를 표현한다. 전체 cat/cons 원본의 기대값은 정정된 **NO**다. 기존 두 기약 후손을 4절로 모의하므로 타깃도 수학적 기대 NO다. 새 웹 실측은 없다. |
| 양 문맥 | 모든 연산자 위치의 step 규칙을 생성하므로 f(g(a))의 바깥/안쪽 선택을 둘 다 모의한다. |
| 빈 sort/열린 항 | 7절 입력과 증인. `varS(iz)`의 의미는 원본 열린 Z:S이며 가짜 ground S 상수가 아니다. |
| 임의 혼합 타깃 | 3절 고정성과 5절 고정 skeleton 논증이 필요하다. 순수 run 불변식만으로 대체하지 않았다. |

## 9. 남은 의무와 실행 요청 범위

1. 일반 정리는 상호 귀납 및 skeleton 논증의 **증명 초안**이다. 신선한 검토자가 성공 step의 endpoint 순수성, 유도 높이/크기의 엄격 감소, 후손에서의 조상 비활성 유지를 공격해야 한다. 교차 검토 전 일반 의미 보존 완료로 취급하지 않는다.
2. 구현 코드가 모든 schematic 변수를 실제로 수집·가드하고 모든 q constructor 위치를 생성하는지는 별도 감사 대상이다. 본문 정리를 기존 emitter의 임의 입력 동작에 검증 없이 붙이지 않는다.
3. 수요 제한의 일반 정리는 쓰지 않았다. 작은 p와 empty 서명은 필요한 membership 의존성을 직접 확인했다. 전체 정리와 p 전용 16규칙 파일을 구분한다.
4. 제품의 order-sorted/IL 변환이 정확한 원본 R를 제공하는지, full/slice 선언 일치, 다중 kind·과적재 등의 지원 확대는 별도 의무다.
5. CONFident 자체 웹이 새 작은 쌍을 실제 수용하고 기대 판정을 내는지는 미실행이다. 주 세션만 직렬 제출할 수 있다. 우선 p 16/17규칙 쌍은 이전 p specialized MAYBE와 다른 입력이다. 다른 파일명으로 raw·해시·예산·KST를 보존해야 하며 실측을 섞지 않는다.
6. MAYBE/TIMEOUT/Unknown은 이 증명 초안의 반례도 성공도 아니다. 기존 `UNVERIFIED-TOOL` 및 원본 자동 YES 금지 정책을 유지한다.

제품·기본 체크아웃·기존 연구 파일·AProVE·git에는 쓰지 않았다. 새 파일은 A 아래만 작성했다. 외부 제출과 새 checker/의미 시뮬레이터 실행은 하지 않았다. 문법 검증만 `syntax-validation.json`에 기록한다.
