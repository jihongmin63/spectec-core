# F — 열린 변수의 선언 sort·identity·공유 치환

2026-11-29 KST. 독립 제안 저장 단계에서 다른 신규 agent 보고를 읽지 않았다.
작업트리 HEAD 기준은 `2b913d6c032afd066f09c42a76ef9a21396b4b58`이다.
제품 변경·checker/시뮬레이터 구현·CONFident 요청·AProVE 조작·git 변경을 하지 않았다.
아래 판정은 **수작업 증인과 작은 계의 논증에 따른 예상값**이다. 외부 도구 실측은 없다.
기존 22회 실측을 새 입력의 결과로 재사용하지 않는다.

## 결론과 독립 아이디어

열린 변수 보존에는 서로 다른 두 층이 필요하다.

1. 원본 항에 이미 존재하는 `Z:S`는 **선언 sort를 보유한 불변 원자 코드**
   `varS(n)`이다. `n`은 기약 자연수 코드이며 다른 원본 변수와 공유하지 않는다.
2. 원본 규칙의 도식 변수 `x:S`는 타깃 규칙의 **메타변수** `X`이다.
   적용할 때 `X := Qρ(σ(x))`를 한 번 선택하고 모든 조건과 RHS가 공유한다.
   `isS(X) ↓ tt`는 이 코드의 정적 선언 typing을 검사한다.

이 구분은 기존 frozen 후보와 중복된다. 새 결과는 역할을 혼동할 때의 구체적 실패,
공유 치환의 정확한 등식, 빈 sort와 ID에 대한 더 작은 입력 및 제한된 증명이다.
새 일반 번역의 완성을 주장하지 않는다. 특히 코드화된 원본 변수에 대한 **원본
치환**은 평범한 타깃 치환과 같지 않다.

## 정확한 인터페이스와 전제

우선 단일 kind, 유한 sort/subsort 부분순서, 유한 고정 arity의 과적재 없는 서명,
선언 typing, 속성/AC/owise 없음, 유한 항, 가산 개수의 선언된 원본 변수를 가정한다.
원본 변수는 고유 identity와 고정 선언 sort 하나를 갖는다. 조건은 일반 JOIN이며
최소 유한 유도로 해석한다. 문맥의 모든 위치에서 축약한다. 좁은 sort 항은 축약
후손의 sort가 아니라 원래 선언 구조로 판정한다.

ID 데이터는 `iz`, `isu(iz)`, `isu(isu(iz))`, …이다.
`idok(iz)→tt`, `idok(isu(N))→tt if idok(N)↓tt`만 ID를 검사한다.
이 생성자들과 모든 `qf`, `varS` 코드 머리에는 축약 규칙을 주지 않는다.
`tt`, `run`, `step`, `idok`, `isS`, `kind`는 코드 생성자와 서로 다르다.

고정된 열린 항들의 유한 변수 집합에 선언 sort를 보존하는 주입 `ρ`를 택한다.

```text
Qρ(Z:S)       = varS(ρ(Z))
Qρ(f(t1,…,tn)) = qf(Qρ(t1),…,Qρ(tn))
```

`S<V`이고 같은 `Z:S`가 V 위치에 나타나도 `varS(ρ(Z))`이다. 문맥이 요구하는
sort에 맞춰 `varV(ρ(Z))`로 바꾸면 같은 변수의 identity가 달라진다.
대신 `isV(varS(N))`를 subsort 포함으로 승인한다.
`A,B<V`가 incomparable이면 `isB(varA(N))`는 승인하지 않는다.
같은 숫자를 다른 선언 sort와 함께 사용한 `varA(iz)`와 `varB(iz)`는 다른 변수다.
같은 원본 변수에는 선언 sort 하나와 코드 하나만 사용한다.

규칙 도식용 인코딩 `Q̂`는 원본 규칙의 변수 `x`를 타깃 메타변수 `Xx`로 옮긴다.
원본의 한 치환 `σ`에 대해 `θ(Xx)=Qρ(σ(x))`라 두면 구조 귀납으로

```text
Q̂(t)θ = Qρ(tσ)
```

가 성립한다. 같은 `x`의 모든 출현에 같은 `Xx`를 쓰는 것이 전제다. 규칙별
도식 변수는 fresh하게 이름을 바꾸되, 이미 항 안에 있는 원본 변수의 `ρ`는
한 peak와 그 후손 전체에서 고정한다. 치환이 새 열린 변수를 도입하면 그
유한 지원에 대해 `ρ`를 주입적으로 확장한다. ID를 `{0,1}`로 제한하지 않는다.

반면 ground 코드 `Qρ(Z:S)=varS(iz)`에 어떤 타깃 치환을 해도 이 코드는 바뀌지
않는다. 원본 `σ(Z)=c:S`라면 `Qρ(Zσ)=qc`다. 따라서 일반적으로
`Qρ(t)θ=Qρ(tσ)`라고 쓰는 것은 틀리다. 위 등식의 왼쪽은 **도식 인코딩 Q̂**다.
원본 변수 치환을 구현하려고 `varS(N)→…` 규칙을 추가하면 불변 원자와 JOIN
복호화 전제를 깨뜨린다.

## 자유 타깃 변수만 사용하는 대안의 실패

원본 `p:S→S; p(x:S)→x`에는 열린 단계 `p(Z:S)→Z:S`가 있다.
`Q(Z)=Z`와 `p(X)→X if isS(X)↓tt`를 쓰면 `isS(Z)`가 기약이어서 이 단계를
잃는다. 타깃 자유 변수에는 원본 선언 sort 정보가 없다. 이를 보완하려고
일반 규칙 `isS(X)→tt`를 넣으면 `X=tt`, `run(qc)`, 다른 sort의 `qc`도 모두
승인된다. 이 규칙의 `X`는 "타깃의 변수 이름인 항"만 검사하는 문법 장치가
아니라 임의 항을 받는 메타변수다.

`varS(N)`만 넣고 ID 검사를 생략해도 충분하지 않다. `varS(idok(iz))`가
`varS(tt)`로 축약되어 원본 변수 identity가 변한다. 따라서 **원본에서 온
순수 변수 코드**는 ground 기약 ID를 가져야 한다. 타깃 자유 변수 `N`은 규칙의
ID 패턴 자리로 사용할 수 있지만 `idok(N)↓tt`가 성공한 구체 치환만 허용한다.
원본 열린 항이 타깃 ground 항이 되는 것은 의도한 재화이며 ground-only 원본
의미로 바꾸는 것이 아니다.

## 작은 쌍 1 — ground 항이 없는 sort의 열린 포크

정확한 원본 음성:

```text
S < V; f:S→V; a,b:V
f(x:S) → a
f(x:S) → b
```

S를 결과 sort로 갖는 함수/상수는 없다. 따라서 선언상 S인 항은 열린 S 변수뿐이다.
V 변수와 sort 없는 kind 항도 원본 영역에 포함한다. 양성은 **`a→b` 한 규칙만**
추가한다. 파일은 `empty-open-{negative,positive}.{ari,cops}`다.

정확한 타깃 공통 규칙은 다음과 같으며 `varV`와 `kind` 규칙까지 파일에 있다.

```text
idok(iz) → tt
idok(isu(N)) → tt                       if idok(N) ↓ tt
kind(varS(N)) → tt                      if idok(N) ↓ tt
kind(varV(N)) → tt                      if idok(N) ↓ tt
kind(qa) → tt
kind(qb) → tt
kind(qf(X)) → tt                        if kind(X) ↓ tt
step(qf(varS(N)),qa) → tt                if idok(N) ↓ tt
step(qf(varS(N)),qb) → tt                if idok(N) ↓ tt
step(qf(X),qf(Y)) → tt                   if step(X,Y) ↓ tt
run(X) → run(Y)                         if kind(X) ↓ tt ∧ step(X,Y) ↓ tt
```

양성에만 `step(qa,qb)→tt`가 추가된다. 선언은 `tt,iz,qa,qb` arity 0,
`isu,idok,varS,varV,kind,qf,run` arity 1, `step` arity 2다.
`varV`는 V 열린 변수도 명시하는 코드다. S 변수를 V 변수로 바꾸지 않는다.

**음성 예상: 원본 NO, 타깃 NO. 실제 유도 증인:**

```text
f(Z:S) → a                         f(Z:S) → b
run(qf(varS(iz))) → run(qa)         run(qf(varS(iz))) → run(qb)
```

`idok(iz)→tt`; `kind(varS(iz))→tt`; `kind(qf(varS(iz)))→tt`로 두 가드가
유한하게 성립한다. `step(qf(varS(iz)),qa)→tt`와 qb 가지도 유한 유도다.
a,b 및 run(qa),run(qb)는 음성에서 각각 다른 기약 항이다. ground S 항의
부재를 이용해 규칙을 삭제하면 원본 비합류를 잘못 숨긴다.

**양성 예상: 원본 YES, 타깃 YES. 실제 JOIN 증인:** 위 포크에
`a→b`와 `run(qa)→run(qb)`가 추가되어 b 및 run(qb)에서 합쳐진다.
`f(f(Z:S))`는 kind 항이고 바깥 f의 S 매칭은 실패하지만 안쪽 축약은 허용된다.

```text
f(f(Z:S)) → f(a) → f(b)
run(qf(qf(varS(iz)))) → run(qf(qa)) → run(qf(qb))
```

이 경로는 `step`의 문맥 규칙으로 유도된다. `f(a)→a` 또는 `f(Z:V)→a`는 없다.

이 작은 양성의 전체 타깃 YES 논증은 제한적으로 가능하다. 성공한 idok/kind/step
검사는 ground 생성자 입력에서만 tt를 낸다. 어떤 보조 규칙도 생성자 코드나 ID를
산출하지 않으므로 비코드 항이 축약되어 순수 코드가 될 수 없다. 성공한 run의 입력은
순수 코드이고, 유일한 동작은 코드의 f(varS(N))를 qa/qb로 바꾸거나 qa를 qb로
바꾸는 것이다. f 개수, 이어서 qa 개수의 사전식 척도가 내려간다. 성공한 테스트의
입력에는 안쪽 redex가 없고 테스트의 결과는 모두 tt다. run의 유일한 포크는
qa/qb 선택이며 qb에서 닫힌다. 임의 보조 문맥/혼합 항의 서로 다른 redex는
독립이고, 실패한 테스트가 내부 축약으로 순수 코드 입력을 새로 얻을 수 없다.
따라서 이 작은 단항 서명의 전체 타깃은 종료하고 국소 포크가 닫힌다.
이는 일반 frozen 타깃의 전체 합류 정리가 아니다.

## 작은 쌍 2 — 추가 변수 하나를 두 JOIN에서 공유

정확한 원본:

```text
S < V; c,d:S; start,good,bad:V
start → bad
start → good if c ↓ x:S ∧ d ↓ x:S        [blocked]
```

`c,d`는 서로 다른 기약 상수다. enabled는 두 번째 조건의 **d 한 출현을 c로**
바꾼다. 파일은 `shared-{blocked,enabled}.{ari,cops}`다.
원본 규칙의 추가 변수 x는 두 조건에서 한 번 선택된다. 열린 S 변수도 허용하지만
기약 c와 열린 변수는 JOIN하지 못한다.

타깃은 idok/정적 isS/원본 kind 코드 규칙과 다음 두 실행 규칙이다.

```text
isS(varS(N)) → tt if idok(N) ↓ tt
isS(qc) → tt; isS(qd) → tt
run(qstart) → run(qbad)
run(qstart) → run(qgood)
  if isS(X) ↓ tt ∧ run(qc) ↓ run(X) ∧ run(qd) ↓ run(X)
```

파일의 kind 규칙은 `varS(N),varV(N)`에 ID 가드를 주고,
`qc,qd,qstart,qgood,qbad`를 승인한다. 코드 생성자는 축약하지 않는다.
enabled에서도 **같은 X**를 유지하고 마지막 조건의 qd만 qc로 바꾼다.

**blocked 예상: 원본 YES, 타깃 YES.** c↓x는 x=c를 요구하고 d↓x는 x=d를
요구하므로 동시에 만족할 수 없다. 타깃도 코드 순수성에 의해 X=qc 및 X=qd를
동시에 요구한다. 따라서 start 및 run(qstart)의 유일한 동작은 bad 쪽이다.
정적 보조 규칙은 성공하면 tt 하나로 합쳐진다.

**enabled 예상: 원본 NO, 타깃 NO. 실제 증인:** x=c, X=qc로 두 JOIN은 같은
기약 항에 대한 반사적 JOIN이다. `start→good,bad` 및
`run(qstart)→run(qgood),run(qbad)`이고 두 결과는 기약이며 다르다.

잘못된 번역이 조건별로 X1,X2를 만들면 blocked에서도 X1=qc,X2=qd로 good을
만든다. 같은 원본 치환의 서로 다른 **JOIN 증인**을 허용하는 것과, 서로 다른
**치환 값**을 허용하는 것은 다르다. 동일 X의 각 run(X)는 서로 다른 후손을
선택해도 되지만 초기 불변 코드는 동일해야 한다.

이 입력은 반사적 JOIN만으로 차이가 나는 공유성 검사다. 일반 JOIN을 matching이나
oriented 조건으로 바꾸어도 된다는 증거는 아니다. 공통 바인더 원본
`b→d; c→d; h(c)→ok; h(d)→ok; start→x if b↓x:S ∧ h(x)↓ok`에서는 x=c를
선택할 수 있다. 실제 증인은 `b→d←c`, `h(c)→ok`이며 결과는 c다.
코드에서도 X=qc로 `run(qb)→run(qd)←run(qc)`를 검사하고 RHS는 run(qc)다.
b가 c로 축약하지 못하므로 X를 b의 도달 후손에만 묶는 방식은 이 단계를 잃는다.
이 일반 JOIN 예는 기존 입력의 의미를 인용한 수작업 증인이며 새 웹 실측이 아니다.

## 작은 쌍 3 — 같은 ID와 다른 ID의 성질 probe

원본 서명과 규칙은 정확히 다음이다.

```text
S < V; pair:S S→V; k:S S→V; good,bad:V
k(x:S,y:S) → good
k(x:S,y:S) → bad if pair(x,y) ↓ pair(z:S,z)
```

S를 결과로 내는 함수/상수는 없다. 고정 열린 시작 항 `k(Z0:S,Z1:S)`에서
Z0≠Z1이면 조건이 불가능하다. `k(Z0:S,Z0:S)`에서는 z=Z0로 가능하다.
**원본 전체 계는 k(Z0,Z0) 때문에 언제나 NO다.** 다음 입력 쌍은 전체 원본
합류 번역이 아니라 이 두 고정 질의의 성질 probe다.

`id-{distinct-blocked,same-enabled}.{ari,cops}`의 공통 규칙은
idok 두 규칙과 `probe→good`, 다음 규칙이다.

```text
probe → bad
 if idok(N) ↓ tt ∧
    run(qpair(varS(iz),varS(isu(iz)))) ↓ run(qpair(varS(N),varS(N)))
```

same-enabled에서는 왼쪽 pair의 두 번째 ID만 `isu(iz)`에서 `iz`로 바꾼다.
run/qpair/varS에는 실행 규칙이 없다. 두 인코딩은 완전히 기약이다.

**distinct-blocked 타깃 예상 YES:** 어떤 N을 골라도 `varS(iz)`와
`varS(isu(iz))`가 동시에 같은 `varS(N)`이 될 수 없다. 두 ID에는 공통 후손도 없다.
**same-enabled 타깃 예상 NO:** N=iz, 두 반사적 JOIN 조건으로 probe→bad가
가능해지며 기약 good/bad 포크가 있다. ID를 모두 하나로 합치거나 매 출현을
fresh ID로 바꾸면 이 대조의 한쪽을 잘못 판단한다.

## 일반 frozen 후보에 요구할 정확한 정리

아래는 구현한 exporter가 아니라 이 변수 층을 받아들이는 일반 후보의 계약이다.
원본 `l→r if s1↓t1,…,sm↓tm`의 모든 도식 변수 x:S에 대해 **같은 Xx**를 써서

```text
step(Q̂(l),Q̂(r)) → tt
 if (각 x:S에 대해 isS(Xx) ↓ tt)
  ∧ run(Q̂(s1)) ↓ run(Q̂(t1)) ∧ … ∧ run(Q̂(sm)) ↓ run(Q̂(tm))
run(X) → run(Y) if kind(X) ↓ tt ∧ step(X,Y) ↓ tt
```

를 만든다. `isS`는 불변 코드의 선언 typing만 검사한다. 각 qf의 각 인수 위치에
`step(qf(…,U,…),qf(…,V,…))→tt if step(U,V)↓tt` 문맥 규칙을 주고,
동일한 다른 인수는 같은 메타변수로 보존한다. 일반 다항 문맥에서는 그 다른
인수의 kind 가드도 요구하여 성공한 step 입력/출력 전체의 순수성을 강하게 만든다.
단일 kind 문맥 축약을 innermost로 제한하지 않는다.

성공한 타깃 결과를 승격하려면 적어도 다음을 증명해야 한다.

- **불변 생성자 반사:** 임의 타깃 항 v가 순수 코드 Qρ(t)로 축약하면 v는 처음부터
  그 순수 코드였다. 어떠한 보조 규칙도 코드/ID 머리를 RHS로 산출하지 않는
  전제가 필요하다. `run(X)→X` 같은 unquote 규칙 하나로 이 논증은 깨진다.
- **typing 역상:** `isS(v)↓tt`이면 v는 원래 선언상 S인 원본 항의 순수 코드다.
  빈 sort 변수도 받아들이고 다른 sort/ID/보조 코드 대입은 막아야 한다.
- **matching 역상:** 순수 Qρ(u)에 root step 규칙을 적용할 때 도식 X의 한 치환을
  추출할 수 있어야 한다. 반복 변수와 변수 선언 sort를 보존해야 한다.
  Q̂와 ground Qρ를 혼동하면 이 명제가 성립하지 않는다.
- **상호 유한 유도:** step의 성공 유도와 원본 한 단계, run 경로와 원본 유한 축약을
  조건 유도 높이/경로 길이에 맞춰 상호 귀납해야 한다. 자기 조건은 더 작은 유도 없이
  정당화하지 않는다. 일반 JOIN 두 팔을 각각 복호화해야 한다.
- **순수 후손과 새 JOIN:** run(Qρ(t))의 모든 타깃 후손은 run(Qρ(u)) 꼴이고 원본
  t→*u여야 한다. run(Qρ(s))↓run(Qρ(t))의 공통 후손도 같은 코드 환경에서
  복호화해야 한다. 원본 단계 모의만으로는 이 결론이 나오지 않는다.
- **전체/제한 영역:** 이 역상 정리들이 성립하면 전체 타깃 합류 YES는 원본 합류
  YES를 함의한다. 원본 YES가 보조/혼합 항을 포함한 전체 타깃 YES까지 함의하는지는
  별도 정리다. 본 보고서에서 후자를 일반화하지 않는다.

상기 일반 정리는 아직 완성된 형식 증명이나 외부 인증을 제공하지 않는다.
여기서는 두 층 치환 등식과 세 작은 대조의 수작업 근거를 제출한다. 보조 기호가
많은 기존 frozen p/바인더/kind의 MAYBE는 의미 반례가 아니라 미증명으로 유지한다.

## 파일 및 검증 범위

새 파일은 F/report.md 및 여섯 `.ari/.cops` 쌍뿐이다. 기존
`2026-11-29-confident-ownweb-join/probe.py`의 **기존 문법 변환 함수**로 COPS를
만들었다. `(format CTRS join)`/`(CONDITIONTYPE JOIN)`의 함수 arity·변수 공유·조건
순서를 유지한다. 새 semantic checker나 simulator를 만들지 않았다.
웹 제출은 주 세션 전용이다. 주 세션이 실행한다면 표의 YES/NO는 예상값과 실제값을
구분해 별도 원시 응답으로 남겨야 한다. 이 보고서에는 외부 수용/판정 성공 주장이 없다.

| 입력 | 역할 | 원본 예상 | 타깃 예상 | 변경 한 가지 |
|---|---|---|---|---|
| empty-open-negative | 전체 작은 번역 | NO | NO | 기준 |
| empty-open-positive | 전체 작은 번역 | YES | YES | 원본 a→b 및 대응 step 한 규칙 추가 |
| shared-blocked | 전체 작은 번역 | YES | YES | 기준 |
| shared-enabled | 전체 작은 번역 | NO | NO | 두 번째 조건 d를 c로 |
| id-distinct-blocked | 고정 열린 질의 probe | 전체 원본은 NO; 질의 불가능 | YES | 기준 |
| id-same-enabled | 고정 열린 질의 probe | 전체 원본은 NO; 질의 가능 | NO | 한 ID를 동일 ID로 |

최종 구문 감사: 2026-11-29 15:56:15 KST, exit 0. 기존 ARI 파서와 기존 COPS
`parse_term`을 각각 재사용해 여섯 쌍의 규칙 AST·조건 순서/변수 공유·정확한 사용
서명을 대조했다. 규칙 수는 empty 11/12, shared 14/14, ID 4/4다. 세 쌍의 단일
변경도 확인했다. F에는 보고서 둘(`report.md`, `review-C.md`)과 입력 12개, 합계
14개 의도한 파일만 있다. 이 감사는 합류성 측정이 아니다.
