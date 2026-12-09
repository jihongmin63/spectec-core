# I → A·B 적대적 교차 검토

작성 2026-11-29T16:05:57.892520+09:00. I/report.md 저장 뒤 A/report.md, B/report.md와 B의 `proof-split-wide-positive.ari`를 읽었다. 웹 제출·새 checker·제품 변경은 없다. 독립 발견은 I/report.md에 그대로 보존했다.

## 결론

**A의 정확한 relational 규칙과 B의 정확한 16-rule proof 규칙에서 새 JOIN이 원본 비합류를 숨기는 반례는 찾지 못했다.** A의 전체 CR 동치는 지원 전제 아래 수학적으로 상당히 구체적인 초안이고, B는 그보다 신중하게 전체 혼합 영역 분해를 남은 의무로 둔다. 이 검토는 양쪽에 대한 독립 형식 인증도 새 외부 실측도 아니다.

실제 반례는 I에서 찾은 `unfold.py`의 `identity0` 이름 충돌이다. A는 relational 규칙만 정리 대상으로 두며 기존 임의 emitter 동작에 자동 적용하지 않으므로 이 반례가 A의 추상 정리를 바로 반박하지는 않는다. B도 아직 일반 exporter를 구현하지 않았다. 두 후보를 실제 코드로 연결할 때에는 이 반례를 회피하는 fresh 변수 관리가 필수다.

## A-1. 반영이 아닌 모의만 증명했는가?

A는 `step(u,v)↓tt`의 성공 역상과 모든 순수 run 후손을 서로 귀납한다. 따라서 단순 원본 단계 모의에서 전체 YES를 도약하는 형식은 아니다. 검토한 핵심 분기는 다음이다.

```text
run(Q(s)) →* W ←* run(Q(t))
```

순수 Q(s) 내부에는 타깃 redex가 없어 각 실제 edge는 run root다. 각 root 조건 step(Q(si),Y)↓tt의 더 작은 유도에서 Y=Q(si+1)를 얻어야 한다. 이를 확보하면 W=run(Q(u))가 강제되고, 같은 W를 양팔에서 복호화하므로 원본 JOIN이 실제로 나온다. 보조 tt나 step 항을 W로 고르는 escape는 없다.

A는 위 `Y`의 endpoint 순수성을 **한 단계 대응의 일부로 명시**했다. 성공 step의 endpoint 순수성을 모의만으로 대체하면 이 핵심이 사라지므로 문구를 약화하면 안 된다.

## A-2. 순환 조건이 귀납 안으로 숨어 들어가는가?

정확한 공격 원본/타깃은 I의 mutual-cycle-negative다.

```text
start→a,b
a→b if c↓d
c→d if a↓b
```

a→b를 처음 유도하려면 더 작은 c↓d 유도, 그 내부에는 다시 더 작은 a↓b가 필요하다. A가 정리 4의 척도를 **조건 JOIN 양팔과 각 edge의 조건을 모두 포함한 유한 증명 트리의 전체 크기**로 정의하면 엄격 감소가 성립한다. 단순 run 경로 길이나 문맥 깊이만을 척도로 삼으면 이 공격을 막지 못한다.

A 본문은 전체 유한 증명 트리 크기라고 명시하여 현재 공격은 실패했다. 역방향 모의에는 별도로 원본 조건 유도 높이와 문맥 깊이에 대한 귀납이 필요하며, A도 별도 언급한다. 이 둘을 하나의 부정확한 "크기가 줄어든다"로 합치지 않는 것이 좋다.

## A-3. arbitrary mixed terms에서 활성 경계가 유지되는가?

기존 p 서명에서 실제 혼합 항은 다음처럼 축약한다.

```text
run(qp(isB(qd))) → run(qp(tt))
run(qp(run(qp(qd)))) → run(qp(run(qd)))
```

두 경로 모두 q 생성자 아래 문맥 축약이다. 따라서 q 머리가 있다는 이유만으로 내부를 inert하다고 주장하면 틀리다. A는 "유효 ground 코드"의 부분항만 inert하다고 정의하여 이 공격을 피한다.

바깥 run이 새로 활성화되려면 qp(tt) 또는 qp(run(qd))가 유효 원본 코드가 되어야 한다. 성공 step 순수성은 이를 거부한다. 역고정성(`u→*D∈C∪N ⇒ u=D`)은 helper/run 머리들이 어느 유효 코드 위치에도 없다는 사실로 뒷받침된다. 보조 계산 결과 tt/run 역시 유효 데이터가 아니므로, 위 조상은 안쪽 계산 뒤에도 활성화되지 않는다.

이 논증은 실제 조건이 성공한 root redex들의 proper subterm이 모두 기약 데이터라는 분류에서 나온다. 단지 현재 두 redex가 비중첩이라는 관찰이나 국소 합류만으로는 비종료 원본의 전체 합류가 나오지 않는다. A는 후손 경계 유지 및 arbitrary finite fork의 성분별 합류를 사용하므로 Newman을 오용하지 않았다.

남는 형식화 요청은 첫 항의 **영구적인 유한 hole 집합**과 skeleton을 정확히 정의하는 것이다. 실제 redex 여부보다 다음 semantic component를 hole로 택하면 편하다.

```text
run(C) 또는 성공 가능한 query(data) 형태의 최대 위치
```

query가 tt가 된 뒤에도 그 hole을 유지하고, source normal form이 된 run도 hole로 남겨야 한다. 그러면 initial hole의 바깥 skeleton이 고정되고 각 유한 fork를 같은 hole별로 합치는 주장이 명확해진다. 현재 초안의 논증을 엄밀하게 쓰는 제안이며 반례는 아니다.

## A-4. source variable identity 환경이 양팔에서 바뀌는가?

`varA(iz)`와 `varB(iz)`는 서로 다른 선언 변수로 복호화해야 한다. 하나의 원본 Z:A가 상위 sort 문맥에 나타나도 코드는 varA로 유지해야 한다. 추가 변수는 이미 존재하는 원본 변수 또는 새 원본 변수를 가리킬 수 있다.

가장 직접적인 정식화는 각 sort마다 가산한 변수 `Z_(S,n):S`를 고정하고 D(varS(n))=Z_(S,n)로 정하는 것이다. 임의 원본 finite peak는 sort를 보존하는 주입으로 여기에 옮긴다. source rewrite가 변수 rename에 equivariant라는 보조 사실이 필요하다. 또는 F처럼 전체 finite proof에서 나타나는 변수 집합에 같은 ρ를 주입적으로 확장해도 된다.

A가 "유한 항마다 ID를 고를 수 있다"고 한 문장은 **각 JOIN 팔에 독립 환경을 택해도 된다**는 의미로 읽으면 부족하다. 다만 A는 같은 공통 코드 W와 Q의 주입성, 고정된 동일 변수 코드를 요구하므로 이를 global 환경으로 명확히 쓰면 공격이 막힌다. 잘못된 독립 재선택을 실제로 허용하는 규칙은 발견하지 못했다.

## A-5. 추상 정리와 기존 생성기 사이의 반례

I의 두 알파 동치 원본은 `f(identity0:B)→a if c↓x:A` 대 `f(u:B)→a if c↓x:A`다. `f(z:B)→b`도 있고 c:A,d:B다. 원본 둘 다 f(d)→a,b로 NO다.

실제 unfold 생성기는 전자에 isB(identity0)와 idok(identity0)를 동시에 요구하여 a 가지를 삭제한다. A의 추상 relational scheme는 생성 ID를 탐지하는 regex가 전혀 없고 모든 schematic 변수의 정적 sort만 검사하므로 이 오류를 만들지 않는다. 따라서 이 발견은 **정리와 구현을 분리해야 할 근거**이며 추상 frozen 전체 CR 동치의 반례가 아니다.

## B-1. proof 문법과 일반 JOIN의 대칭성을 깨뜨릴 수 있는가?

B의 실제 규칙:

```text
reach(rfl,X,X)→tt if wf(X)↓tt
reach(sn(P,Q,Z),X,Y)→tt if step(P,X,Z)↓tt ∧ reach(Q,Z,Y)↓tt
jcheck(jp(P,Q,Z),X,Y)→tt if reach(P,X,Z)↓tt ∧ reach(Q,Y,Z)↓tt
```

같은 Z로 두 독립 유한 경로를 검사하므로 일반 JOIN이다. X→*Y 한 방향을 요구하지 않는다. 원본 b→d←c에서 b→*c가 없어도 `jp`는 공통 d를 받아들일 수 있다.

반복 변수의 서로 다른 출현이 나중에 서로 다른 후손으로 갈 수 있다는 I의 예 `pair(a,a)→pair(d,a)→pair(d,e)` 역시 두 경로 proof에 문맥 step들을 나열하면 표현 가능하다. Xi 공유를 proof 전체에서 동일시하되 경로까지 동일시하는 규칙은 B에 없다. 공격은 실패했다.

## B-2. 자기 증명·순환 증거를 유한 항으로 위장하기

narrow split에서 b→c proof의 rbc(X,J)는 X=qc일 경우 b↓c를 증명하는 J를 포함한다. 그 J의 reach 경로 안에 b→c proof가 다시 있어야 한다. 유한 first-order proof 항에 실제 순환을 넣을 수 없고 검사 호출마다 proof 필드가 엄격한 부분항으로 내려가므로 최초 성공이 없다.

X=varA(N)인 경우에도 그 변수 코드로 가는 source/target step이 없으므로 도착할 수 없다. X=qa는 정적 isA가 거부한다. 따라서 음성 run(qb)/run(qc) peak를 proof 데이터로 합치는 witness를 찾지 못했다.

양성은 실제 파일의 wf(X)로 X=qb를 선택한다.

```text
reach(rfl,qb,qb)→tt
jcheck(jp(rfl,rfl,qb),qb,qb)→tt
step(rbc(qb,jp(rfl,rfl,qb)),qb,qc)→tt
run(qb)→run(qc)
```

모든 조건이 유한하고 strict-subproof 관계를 만족한다.

## B-3. 증거 payload에 보조 실행을 숨기기

```text
J = jp(run(qa),rfl,qb)
P = rbc(qc,run(qa))
I = idok(iz)
```

첫째는 reach의 proof 머리가 run에서 rfl/sn으로 바뀌지 못하고, 둘째는 jcheck의 proof 머리가 run에서 jp로 바뀌지 못한다. 셋째는 ID 검사 실패다. 일반 rr(E,J,...)의 모든 evidence 필드가 실제 검사 대상일 때만 같은 결론을 일반화할 수 있다.

역순수성 I1 **하나만으로** I2 성공 검사 순수성이 따라오는 것은 아니다. 예를 들어 임의 무검사 payload K를 허용한 `step(rab(K),qa,qb)→tt`라면 K=run(qa)를 넣어 성공 검사의 입력 내부에도 redex를 만들 수 있다. 이것은 B의 실제 규칙에는 없는 변형이고, B 본문도 모든 proof 필드의 검증을 전제로 제한한다. 일반 스키마 구현 시 이 제한을 기계적으로 확인해야 한다. 무검사 payload 반례는 I2와 비중첩 논증을 반박하지만 그것만으로 전체 CR 실패가 자동으로 생긴다는 주장은 하지 않는다.

## B-4. 전체 타깃 합류를 어디까지 주장할 수 있는가?

정확한 16-rule 계의 데이터 문법은 유한 constructor tree이고 모든 proof 필드가 검사된다. 각 성공 query의 인자는 ground 불변 데이터라 내부 redex가 없고, query rhs는 tt다. run은 순수 코드 사이에만 움직인다. 따라서 A와 같은 skeleton 논증을 작은 계에 적용할 수 있어 wide positive의 전체 YES 기대값에 수동 근거는 있다.

일반 proof schema의 모든 typing/context/data 필드가 아직 정확하게 직렬화되지 않았으므로, B가 일반 전체 CR 동치를 미완료로 둔 것은 타당하다. 미구현 general schema를 16-rule 입력의 성공으로 증명했다고 볼 수 없고, 실제 웹 결과도 NOT-RUN이다.

## 공통 결론과 다음 검증점

- 새 타깃 JOIN 복호화는 양쪽 모두 원본 모의보다 강한 불변식과 역방향 의무를 제시한다. 현재 찾은 반례는 가드/ID/신선성 전제를 약화했을 때의 것이며, 정확한 A/B 스키마에 대한 완성 반례는 아니다.
- A의 장점은 추가 증거 생성자를 도입하지 않은 채 임의 혼합 영역을 직접 다루는 점이다. B의 strict proof-subterm 논증은 유한 조건 유도의 측도를 명시적으로 드러내지만 기호/변수와 검사 의무를 늘린다. 실용성은 아직 외부 수용/판정 결과를 기다려야 한다.
- parent가 비교 제출한다면 A의 p relational 양성/음성과 B의 split narrow/wide는 서로 다른 질문이다. 판정 횟수를 번역 전체 성공률로 합치지 않아야 한다.
- I의 알파 충돌 쌍은 기존 unfold와 abstract scheme의 차이를 실제 드러내므로 기존 생성기의 일반성을 주장하기 전에 처리해야 한다. 이 검토에서는 수정하지 않았다.

A/B/F와 제품·기존 증거는 수정하지 않았고 I/review-A-B.md만 추가했다. 반례 탐색 실패를 일반 건전성 인증으로 사용하지 않는다.
