# H 자체 웹 NO 충돌: 전체 규칙의 유한 JOIN과 축소 Mace4 질의

작성: 2026-11-29T16:13:31.076862+09:00 KST.

**H의 타깃 예상 YES는 유지한다. 저장된 자체 웹의 최상위 NO도 원문 그대로 유지한다.**
두 기록은 명세된 일반 JOIN 의미에서 충돌한다. 원시 응답을 읽어 확인한 사실과
usable-rule pruning을 원인으로 보는 추론을 아래에서 나눈다. 기존 입력·기대값·측정·응답을
수정하지 않았고, 재실행·checker 구현·checker 수정도 하지 않았다.

## 1. 실측 및 증거 식별

| 기존 제출 | 원본 예상 | 타깃 예상 | 서비스 최상위 | 예산 | HTTP wall time |
|---|---|---|---|---:|---:|
| tensor-split-v2-negative | NO | YES | NO | 120초 | 21.201초 |
| tensor-split-v2-positive | YES | YES | YES | 120초 | 20.757초 |

`negative`라는 파일명은 원본 split-witness 음성을 뜻하며 타깃 NO를 예상한다는 뜻이 아니다.
음성 제출 시각은 2026-11-29 16:09:02.589–16:09:23.791 KST,
양성은 16:09:23.792–16:09:44.550 KST다. 자체 웹 폼 라벨은 CONFident v1.0이고
실행 바이너리 버전은 unknown, 정책은 `UNVERIFIED-TOOL; target result only`다.
두 측정 모두 명시적 TIMEOUT이 아니다.

- [음성 요청](../web/21-tensor-split-negative/request.json)
- [음성 입력 ARI](../web/21-tensor-split-negative/input.ari), [COPS](../web/21-tensor-split-negative/input.cops)
- [음성 원시 HTML](../web/21-tensor-split-negative/response.html), [텍스트 응답](../web/21-tensor-split-negative/response.txt)
- [음성 측정](../web/21-tensor-split-negative/result.json), [양성 측정](../web/22-tensor-split-positive/result.json)

음성 제출 COPS SHA-256:
`2c540a5579513915b2e44dee87f46bf07e67c138430216645db3935510367419`.
H 최종 v2 파일과 저장된 `web/21.../input.cops`는 바이트·해시가 같다.
음성 ARI도 두 위치에서
`8b05b492f67ecbce9e44cce468201a9950880d464656d994ad8dca80cafa7fcc`로 같다.
응답 HTML은 `6b8794ce0ce1d2415edad6d56e07502d50d2ad2c1d6e5834dd75cb2c42077ed8`,
텍스트는 `74b16897096a87991c8edfc822e036e8cfea894a1f9edd6bcbdb0d26141bf22d`다.
`result.json`의 raw 해시는 HTML의 해시이며 텍스트 해시와 혼동하지 않는다.

## 2. 확정 관찰: 서비스는 JOIN과 전체 입력을 처음에는 그대로 읽었다

음성 응답의 1행은 실제 최상위 `NO`다. 중간 하위 도구의 라벨을 최상위로 오독한 것이 아니다.
처음 Confluence Problem 및 Clean CTRS Procedure에는 네 규칙이 모두 있다
(텍스트 응답 19–22행, 48–51행).

```text
a → b
a → c
isA(c) → tt
b → c  if pair(isA(x),b) ↓ pair(tt,x)
```

조건은 원시 출력에서 `->*<-`로 표시되고, replacement map은 isA의 인자 1과
pair의 인자 1,2를 모두 허용한다. 따라서 입력이 oriented 조건이나 frozen pair로
재해석된 흔적은 없다. 원본 sort 제한은 이 타깃에 존재하지 않는다. x는 추가변수이며
타깃의 합법적인 한 치환 x=a를 아래 증인에서 사용한다.

## 3. 확정 관찰: 앞선 Prover9는 실제로 조건의 feasibility를 증명했다

CRule InfChecker가 b 규칙 자체의 조건을 검사하는 첫 질의는
`∃x. pair(isA(x),b) ↓ pair(tt,x)`다(99–100행).
첫 `Usable Rules`에는 a→b, a→c를 포함한 네 규칙이 모두 있다(106–110행).
실제 Prover9 가정에도 두 a replacement 사실과 isA(c)→tt가 들어간다.

Prover9 proof의 다음 절이 원시 응답에 남아 있다.

```text
14  a → b
15  a → c
21  pair(x,a) → pair(x,b)
26  isA(a) → isA(c)
62  pair(isA(a),x) → pair(isA(c),x)
108 pair(isA(c),x) →* pair(tt,x)
```

전체 증명에서 existential goal의 부정이 모순에 이르며 `THEOREM PROVED`가 나온다
(462행). 이어 서비스 자체가 `The problem is feasible.`을 출력한다(469행).
`CRule ... Proof: NO`는 이 **infeasibility** 질의가 NO라는 하위 결과이며,
타깃 전체의 최상위 NO와 구별해야 한다.
이 Prover9 결과는 조건 성립에 관한 것이고 전체 합류성을 증명한 출력은 아니다.

## 4. 도구와 무관한 명시적 유한 JOIN 증인

b 조건부 규칙을 사용하지 않는 무조건 부분을 R₁이라 하자.

```text
R₁ = { a→b, a→c, isA(c)→tt }
```

한 치환 x=a와 하나의 공통 후손 `pair(tt,b)`에 대해:

```text
pair(isA(a),b)
   →R₁ pair(isA(c),b)           [a→c, pair 1 / isA 1 문맥]
   →R₁ pair(tt,b)               [isA(c)→tt, pair 1 문맥]

pair(tt,a)
   →R₁ pair(tt,b)               [a→b, pair 2 문맥]
```

따라서 조건은 낮은 단계 R₁에서 성립하고 b→c는 그 다음 유한 조건 유도 단계에서 발화한다.
순환 조건으로 b→c를 먼저 가정하지 않는다. 이 조건 증인은 모든 x 출현에 같은 a를 넣는다.
이로써 원시 응답이 만든 critical pair `<b,c>`는 `b→c←*c`에서 JOIN한다.

더 강하게, 전체 타깃 T의 관계는 다음 무조건 ground TRS U의 관계와 같다.

```text
U = { a→b, a→c, b→c, isA(c)→tt }
```

T의 규칙 머리는 U의 규칙을 넘지 않으므로 T⊆U다. 반대로 세 무조건 규칙은 T에 있고
위 조건 증인으로 b→c도 모든 문맥에서 T에 있으므로 U⊆T다.
U는 종료한다: a,b,c,tt에 각각 무게 3,2,1,0을 주고 다른 기호는 1+인자 무게 합을 쓴다.
유일한 비자명 ground overlap a→b,c는 b→c로 닫힌다. 따라서 U와 T는 임의 열린·혼합항을
포함해 합류다. 이 수동 관계 증명은 서비스 NO를 따라 변경하지 않는다.

## 5. 확정 관찰: 뒤의 Mace4 질의는 두 a 규칙을 뺐다

서비스는 `<b,c>`에 대해 `Infeasible Convergence No Conditions CCP Procedure`로 넘어간다
(593행). 질의 조건은 `b→*z0, c→*z0`다(620–621행).
이 단계의 바깥 `Infeasibility Problem` 프린트에는 여전히 네 규칙이 있지만,
**실제 `Usable Rules`와 Mace4 INPUT 가정에는 다음 둘만 있다**(627–629행 및 646행 이후).

```text
b → c  if pair(isA(x),b) ↓ pair(tt,x)
isA(c) → tt
```

a→b, a→c가 실제 Mace4 가정에서 빠진 점은 usable-rule 요약의 단순 표시 문제가 아니다.
Mace4 goal은 `∃z. b→*z ∧ c→*z`이고, congruence·reflexivity·transitivity·joinability 공리는 있다.
두 replacement 사실만 빠진다.

Mace4는 다음 2원소 모델을 출력한다(697행, cooked interpretation 753–780행).

```text
b=0, c=1, tt=0
isA(0)=1, isA(1)=0
pair(0,0)=0, pair(0,1)=1, pair(1,0)=1, pair(1,1)=0
→, →*, ↓ 는 모두 {(0,0),(1,1)}
```

이 축소 모델에서는 x=0,1 어느 경우에도
`pair(isA(x),b)`와 `pair(tt,x)`의 값이 다르다. b 조건부 규칙은 vacuous하고,
isA(c)=tt이므로 남은 무조건 규칙은 만족한다. b와 c는 다르므로 goal은 거짓이다.
서비스는 이를 근거로 `The problem is infeasible.`(783행),
`The problem is not confluent.`(786행)를 출력한다.

**이 모델은 원래 전체 가정의 모델로 확장될 수 없다.**
a→b와 a→c를 되넣고 →를 이 출력 모델의 identity 관계로 유지하면,
해석값 a는 동시에 b=0과 c=1이어야 한다. 두 원소가 다르므로 불가능하다.
따라서 이 저장된 Mace4 모델은 원래 전체 이론에서 b,c의 JOIN 불가능성을 인증하지 못한다.
이는 모델 표 자체에서 확인되는 논리적 한계다.

## 6. 원인 추론과 아직 확정하지 않은 범위

관찰과 독립 증인을 함께 보면, **뒤쪽 usable-rule pruning이 추가변수 x=a의 증인에
필요한 a→b,a→c를 누락하여 전체 JOIN을 축소 문제의 non-JOIN으로 잘못 넘긴 것**이
가장 직접적인 원인 설명이다. b,c에서 시작하는 겉보기 의존성만으로는
조건의 추가변수에 들어갈 항 a와 그 축약 규칙을 포괄하지 못한다.
이 설명은 앞선 전체 규칙 Prover9 질의가 성공하고, 뒤의 축소 Mace4 질의가 실패한 차이와 맞는다.

다만 실행 바이너리·소스를 확보하거나 해당 pruning 구현을 검사하지 않았다.
어느 함수/버전/옵션에서 왜 그 규칙 집합이 선택됐는지까지 확정한 것은 아니다.
서버가 사용하는 도구 전체의 일반적인 불건전성 범위, 모든 JOIN extra-variable 입력의
실패, 다른 저장된 YES/NO의 옳고 그름으로 확대하지 않는다.
특정 source-level 결함이나 수정안을 구현했다고도 하지 않는다.

현재 확정할 수 있는 결론은 다음 세 가지다.

1. 저장된 서비스 최상위 NO는 명시적인 유한 JOIN 및 전체 타깃 CR 논증과 충돌한다.
2. NO 직전 Mace4 증거는 전체 입력보다 약한 가정 집합의 모델이며, 원래 질의의 반례가 아니다.
3. 두 a 규칙을 누락한 pruning이 이 충돌을 설명하는 유력 원인이다. 구현 수준 원인 확정은 미실시다.

## 7. 판정 보존과 전달

서비스 실측 `NO`를 YES나 MAYBE로 덮어쓰지 않는다. 수동 예상 targetYES도 serviceNO에
맞춰 바꾸지 않는다. `unexpected/contradictory NO`로 두 축을 함께 기록한다.
원본 sorted 음성은 여전히 NO이고, 이 결과는 product JOIN 번역을 성공안으로 만들지 않는다.
양성 서비스 YES는 기존 무조건 b→c를 더한 별도 입력의 실측이며 음성의 충돌을 해소하지 않는다.

J의 G/H/I 교차 검토 담당자에게 원시 응답 경로와 이 충돌을 전달했다.
새 쓰기는 H/web-discrepancy.md뿐이며 기존 H 입력·보고·manifest와 web 측정물은 보존했다.
