# H 독립 연구: 직접 JOIN의 동기화 한계와 원전 정리 적용 범위

작성: 2026-11-29 15:59 KST. 기준 HEAD `2b913d6c032afd066f09c42a76ef9a21396b4b58`.
이 문서는 COMMON 및 지정된 이전 세션 자료만 읽고 작성했다. 다른 신규 agent의 보고는 아직 읽지 않았다.
제품 구현, checker/시뮬레이터 작성, CONFident/AProVE 실행은 하지 않았다.

## 결론과 독립 제안

**일반 좁은 바인더와 kind를 해결하는 새 직접 JOIN 번역을 확보하지 못했다.**
독립적으로 검토한 `sort 검사 + 원래 JOIN을 하나의 product JOIN으로 묶기`는 실패한다.
아래 정확한 반례는 두 조건의 단순한 conjunction뿐 아니라 **한 JOIN 조건 안의 같은 변수**도
각 출현의 서로 다른 후손 선택을 동기화하지 못함을 보인다.

문헌에서는 무조건 many-sorted TRS의 혼합항을 다룰 수 있는 persistence 정리와,
JOIN unraveling의 reduction soundness를 확인했다. 어느 것도 현재의 정적 sort/JOIN 인코더를
증명 없이 대체하지 않는다. 특히 **원본 끝점 사이 축약 반영과 새 공통 후손 복호화는 별개**다.

## 1. 기각한 직접 후보: 하나의 product JOIN

### 정확한 원본 선언과 규칙

단일 kind, 과적재 없음, 고유 arity, 다른 속성 없음. 유한 subsort 선언:

```text
A < Val
 a : Val
 b : Val
 c : A
 x : A

 a → b
 a → c
 b → c  if b ↓ x
```

변수의 한 치환을 모든 출현이 공유하고, 조건은 대칭적인 일반 JOIN이며 최소 유한 유도로 해석한다.
이 서명에서 정적으로 A인 항은 `c`와 선언이 A인 열린 변수뿐이다. `a`는 A가 아니다.
음성 원본은 NO: `b`에는 더 낮은 높이의 유한 유도로 가능한 축약이 없고,
`b`는 `c` 또는 열린 A 변수와 JOIN하지 못한다. 따라서 `a→b`와 `a→c`는 합쳐지지 않는다.
양성 원본은 **무조건 `b→c` 한 개만 추가**하며 YES다.

### 정확한 타깃

ARI/COPS는 sort 없는 단일 서명이다. 변수 `x`는 한 타깃 치환을 공유한다.
`pair/2`, `isA/1`, `tt/0`은 신선한 보조 기호이고 pair에는 어떤 규칙도 없다.

```text
 a → b
 a → c
 isA(c) → tt
 b → c  if pair(isA(x),b) ↓ pair(tt,x)
```

양성 타깃은 `b→c` 한 규칙만 추가한다. 실제 파일은
`tensor-split-negative.{ari,cops}`, `tensor-split-positive.{ari,cops}`다.
이것은 이미 반박된 전역 가드의 성공안 재제안이 아니다. **동기화 수선안도 실패한다는 새 음성 증인**이다.

### 유한 JOIN 증인

`x=a`로 선택하면 원래 무조건 규칙만 사용하여 다음이 성립한다.

```text
pair(isA(a),b) → pair(isA(c),b) → pair(tt,b)
pair(tt,a)     → pair(tt,b)
```

따라서 타깃 `b→c`의 조건은 더 낮은 유도 높이에서 성립한다. 순환적 정당화가 아니다.
한 치환 `x=a`를 사용했지만 첫 출현은 c 후손, 둘째 출현은 b 후손을 선택한다.
`pair`가 조건의 두 구성 성분을 묶는 것만으로는 이를 차단할 수 없다.

타깃 음성 입력의 전체 관계는 다음 무조건 ground TRS U의 관계와 같다.

```text
U = { a→b, a→c, b→c, isA(c)→tt }
```

한 방향은 모든 조건부 b 단계를 U가 포함하기 때문이고, 반대 방향은 위 증인이
모든 문맥의 b 단계를 가능하게 하므로 성립한다. U는 종료한다
(각 a,b,c,tt에 무게 3,2,1,0; 다른 기호는 1+인자 합). 비자명 ground overlap은
`a→b,c`뿐이며 `b→c`로 JOIN한다. 그 외 규칙 머리는 겹치지 않는다.
그러므로 U 및 두 타깃은 임의 열린·혼합항을 포함해 합류다.

| 사례 | 원본 예상 | 타깃 전체 예상 | 상태 |
|---|---|---|---|
| tensor-split-negative | NO | YES | 위 증인과 U 관계 동치에 의한 논증; 외부 미실행 |
| tensor-split-positive | YES | YES | b→c 한 규칙 추가; 외부 미실행 |

열린 원본을 상수로 나열해 제거하지 않았다. 원본 음성에서 열린 A 변수는 기약이고 b와 다르다.
타깃 전체 YES 논증은 열린 항을 포함한 ground-rule TRS의 문맥 폐쇄를 직접 다룬다.
타깃 extra variable에 보조항을 대입해도 b→c 이외의 원본 머리 규칙은 생기지 않으므로
위 U 관계 동치는 임의 보조항 대입에도 유지된다.

## 2. 직접 mutable sort 검사에 대한 작은 불가능성 보조정리

다음은 외부 문헌 정리가 아니라 이 보고의 독립적인 관찰이다.

가정: 번역 E가 `a→*c`를 `E(a)→*E(c)`로 모의하고, 타깃은 모든 문맥의 축약을 허용하며,
정적 sort 검사를 신선한 문맥 `G_A[ E(t) ]↓tt`의 성공으로 나타낸다.
`G_A[E(c)]→*tt`라면 문맥 폐쇄에 의해
`G_A[E(a)]→*G_A[E(c)]→*tt`도 성립한다.
따라서 `a`가 정적 A가 아니고 c가 A인 위 서명에서는 이 검사가 정확할 수 없다.

이는 모든 가능한 ARI 인코딩의 불가능성 정리가 아니다. **검사 대상 자체가 원본 축약을
따르는 직접 표현**에만 적용한다. 불변 Q(t), 증명/상태 데이터, zipper처럼 정적 자료를
동적 축약과 분리하는 표현은 가정 밖이다. 대신 그 표현은 순수 후손과 JOIN 복호화를
각각 증명해야 한다. 원래 term을 같은 pair 안에 복사하는 것만으로는 불변 자료가 되지 않는다.

## 3. 실제 웹으로 확인한 원전과 적용 범위

아래 세 논문은 실제 웹에서 원문 PDF를 열어 정리·정의를 확인했다.
후보 문헌 검색 결과나 2차 문헌의 정리 요약만으로 적용하지 않았다.
직접 인용문은 쓰지 않았으며 정리 내용은 필요한 범위만 재서술한다.

### Aoto–Toyama 1997: sort 제거 persistence

원전: [Persistency of Confluence, JUCS 3(11), 1134–1147](https://www.jucs.org/jucs_3_11/persistency_of_confluence/Aoto_T.pdf).
**Theorem 27, p.1145(PDF p.12)**: many-sorted TRS의 합류성과 sort를 지운 TRS의 합류성은 동치다.
§2.1(p.1136)의 규칙 전제는 비변수 LHS, 동일 sort인 양변, `Var(r)⊆Var(l)`이며 조건은 없다.
각 sort마다 가산 무한한 typed 변수를 두고 sort를 보존하는 치환을 사용한다.
left-linearity·종료성·ground inhabitedness는 이 정리의 별도 전제가 아니다.

적용 가능: 보조 machine의 **무조건**, sort 보존 TRS를 실제로 구성했다면,
그 machine의 모든 well-sorted 열린 항 합류성을 증명하여 unsorted 혼합항 전체로 올리는 데 쓸 수 있다.
이 경우에도 기호의 sort 부착과 각 규칙 typing을 먼저 제시해야 한다.
불적용: 일반 JOIN 규칙, extra RHS 변수, subsort/kind 축약, mutable membership 추가를
이 정리로 한 번에 정당화할 수 없다. 위 source→target은 이 정리의 transformation이 아니다.

### Nishida–Sakai–Sakabe 2012: JOIN unraveling

원전: [Soundness of Unravelings … Ultra-Properties Related to Linearity](https://lmcs.episciences.org/669/pdf), LMCS 8(3:4), 1–49.
**Definition 5.7, p.23**의 UJ는 양 조건항을 모두 helper에 넣고 같은 후손을 비선형 LHS로 맞춘다.
**Corollary 5.14, p.25**는 left-linear join 3-CTRS에 대한 UJ의 **reduction soundness**다.
3형의 전제는 `Var(r)⊆Var(l,conditions)`이며 LL은 LHS 선형성이다(§2).

적용 가능: 이미 의미가 맞는 unsorted JOIN CTRS가 마련되고 LL/3형 조건이 맞을 때
원본 서명 끝점 사이 축약의 반영을 지원한다. **조건을 방향화하는 정리가 아니다.**
불적용: 타깃 helper가 공통 후손인 JOIN을 원본 공통 후손으로 되돌리는 것은 이 결과 자체의
진술이 아니다. 정적 sort 검증도 제공하지 않는다. UJ의 첫 규칙에 extra variable이 남는
실제 입력 지원과 ev-safe 관련 정의도 별도로 감사해야 한다. 본 연구에서는 unravel하지 않았다.

### Gmeiner 2017: confluence reflection에 필요한 더 강한 결과

원전: [Confluence of Conditional Term Rewrite Systems via Transformations](https://arxiv.org/pdf/1701.00638), EPTCS 235, 32–45.
**Theorem 22, p.42(PDF p.11)**: R가 right-stable DCTRS이고 Useq(R)가 종료하며 합류이면 R는 합류다.
§2의 조건은 oriented이며, deterministic은 `Var(si)⊆Var(l,t1,…,t(i-1))`이다.
right-stable은 각 ti가 선형 constructor term 또는 ground irreducible term이고,
그 변수가 l 및 현재 si까지 앞서 쓰인 변수와 분리된다는 뜻이다.

적용 가능: 이 전제를 만족하는 oriented 보조 계산계를 따로 구성한 후 그 계의 합류성으로
되돌아오는 제한된 경로다. **Lemma 21**은 JOIN soundness를 따로 확보하고
**Lemma 20**은 그것으로 합류성을 반영한다는 점이 현재 증명의 체크리스트와 직접 맞는다.
불적용: 원본 JOIN을 oriented로 재해석하거나 단순 종료성 TSV를 operational 전제로 재사용할 수 없다.
현재 일반 narrow/repeated binder를 이 정리에 대입했다는 주장은 하지 않는다.

## 4. 부모 세션에 전달할 검토 기준

1. 문헌의 reduction soundness를 새 helper 공통 후손의 JOIN 복호화로 읽지 않는다.
2. Aoto–Toyama를 쓰려면 보조 규칙이 무조건 sort 보존 TRS라는 증거를 먼저 낸다.
3. 정적 치환의 한 선택과 조건항들의 JOIN 후손 선택을 구별한다.
4. 순수 코드에서의 단계 모의, 모든 후손의 복호화, 임의 혼합항 합류성을 각각 논증한다.
5. 다른 후보가 저 네 의무를 만족하면 이 직접 후보의 실패가 그 후보의 반례인 것은 아니다.

## 5. 보존·검증

쓰기 범위는 이 H 디렉터리뿐이다. `.ari/.cops`의 기호·arity·규칙·조건·동일 변수 사용은
수작업 대조했고 파일 해시는 `artifact-manifest.json`에 남긴다. 새 검사기나 생성기는 작성하지 않았다.
외부 도구 판정은 없으며 예상 YES/NO와 관계 증명을 구분한다. 따라서 CONFident 수용 여부도 미확인이다.
이 독립 보고 저장 후에만 E 보고 및 zipper-v2를 읽고 `review-E.md`를 별도 작성한다.
