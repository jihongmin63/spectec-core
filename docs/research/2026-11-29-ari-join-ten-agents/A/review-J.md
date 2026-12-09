# A → J 교차 검토

작성 2026-11-29T16:14:51.339183+09:00. J 독립본의 저장 해시 `6a0760b64af9ca2663af3e801df0d63c89e9b21eb55c4e495349d229f5aa5014`를 확인한 뒤 [J/report.md](../J/report.md)와 split 실제 입력을 읽었다. J 독립본은 A가 읽기 전에 확정되었다. J 원본 7개 산출물은 독립 manifest와 해시가 같다. 이 검토는 문서·규칙의 수학 검토와 구문 감사이며 새 웹 요청·의미 checker·제품 변경은 없다.

## 결론

**J의 정확한 frozen relational 스키마에서 원본 비합류를 새 JOIN으로 숨기는 반례는 찾지 못했다.** single-kind/no-overload/전 변수 가드/불변 자료/유한 조건 유도의 범위 안에서 A와 같은 계열의 증명 초안이다. J가 generic run과 context-step 양 끝에 명시한 kind 가드는 합법적인 원본 단계를 잃지 않는 중복 가드이며, 성공 endpoint 순수성을 더 직접적으로 보이게 한다.

사례 설명에 사실 오류 두 곳을 찾았다. 둘 다 일반 frozen 스키마의 반례는 아니지만 정확한 차단 이유와 한 단계/다단계 증인을 수정해야 한다. J에게 전달했고 독립본을 보존한 별도 errata를 남기겠다는 답을 받았다. §7 직접 가드의 no-recovery fragment는 구체 규칙 집합·전체 역방향 증명을 따로 확정해야 하며 frozen 정리와 합쳐 인증하지 않는다.

## 1. 실제 split 입력과 일반 JOIN 검토

J의 전체 원본은 다음이다.

```text
A<Val; a,b:Val; c:A
R-: a→b; a→c; b→c if b↓x:A
R+: R-에 b→c 한 규칙 추가
```

실제 ARI/COPS 음성은 17규칙, 양성은 18규칙이며 오직 `step(qb,qc)→tt` 하나가 추가된다. 두 형식의 규칙 AST, 조건 순서, 반복 변수 이름, `(VAR n x y)`, arity가 일치한다. 감사는 [review-J-validation.json](review-J-validation.json)에 있다. 조건은 모두 JOIN이고 matching/oriented 대체가 없다.

음성에서 isA의 성공 가능한 인자는 qc 또는 `vA(num(n))`다. qa는 불변 데이터이며 isA에 맞는 선언이 없으므로 `x=qa` 공격은 막힌다. step(qb,qc)의 최초 성공 유도를 가정하면 run(qb)의 qc/열린 A 변수 JOIN을 더 작은 유도에서 만들어야 한다. 그 아래에는 qb를 바꾸는 step가 없으므로 유한 유도 모순이다. 실제 타깃 peak는:

```text
run(qa) → run(qb)
run(qa) → run(qc)
```

음성의 두 끝은 기약이며 JOIN하지 않는다. 양성의 한 step bridge가 run(qb)→run(qc)를 준다. 이 작은 쌍의 source/target 수학적 기대 NO/YES는 정확하다. J 독립본 작성 당시 외부 미실행과 이후 실제 checker 판정은 별도 증거층이며, 이 검토의 결론은 외부 판정에 의존하지 않는다.

## 2. J가 추가한 kind 가드는 의미를 바꾸는가?

J context 규칙은 모든 Xi와 새 Y의 kind를 요구한다.

```text
step(qf(X1,...,Xi,...,Xn),qf(X1,...,Y,...,Xn))→tt
 if ∧j kind(Xj)↓tt ∧ kind(Y)↓tt ∧ step(Xi,Y)↓tt
```

원본 같은-kind 문맥 한 단계에서는 모든 Xi와 Y가 원본 K 항이다. 정적 kind completeness로 이 조건들은 항상 유한 증명을 가지므로 원본 단계를 차단하지 않는다. 반대로 이 가드들은 모든 endpoint를 직접 유효 코드로 제한한다. kind는 선언 input sort가 아니라 원본 K 구문 전체를 승인하므로 kind-only 문맥과 sort 회복은 남는다. vS의 ID 안에 context-step를 만들지 않는 것도 정확하다. ID는 원본 축약 위치가 아니다.

J의 실행 규칙:

```text
run(X)→run(Y) if kind(X)↓tt ∧ kind(Y)↓tt ∧ step(X,Y)↓tt
```

여기서 kind/step가 같은 X,Y를 사용한다. X/Y의 두 가드가 서로 다른 값으로 갈라지지 않는다. 순수 코드 자체가 불변이므로 split-witness의 서로 다른 원본 후손을 type/JOIN 증인으로 재사용할 수 없다. A의 가드 최소형에서는 Step 성공 endpoint 순수성으로 이 kind 조건들을 유도한다. J의 더 많은 가드는 그 의무를 명시적으로 기록한 것이며, 독립 검토한 정확한 범위에서는 관계를 더 넓히거나 원본 모의를 잃는 사례를 찾지 못했다.

## 3. 성공 순수성·JOIN 역방향 공격

J 모든 RHS root는 tt 또는 run이다. q/v/ID 생성자 어느 위치에도 이 root가 허용되지 않는다. 따라서 `u→*d∈D∪I ⇒ u=d`라는 고정성은 조건 유도 전에 구문만으로 성립한다. 다음 혼합 항에서 내부 계산은 실제로 가능하지만 데이터로 회복되지는 않는다.

```text
isB(isB(qd)) → isB(tt)
run(qp(isB(qd))) → run(qp(tt))
run(qp(run(qp(qd)))) → run(qp(run(qd)))
vB(idok(iz)) → vB(tt)
```

여기서 마지막 두 조상 run/vB가 유효 object 코드가 되거나 B 치환으로 승인되는 경로는 없다. target 자유 변수도 source object-variable 코드가 아니므로 임의 X를 그대로 B로 받아들이지 않는다.

원본 root-step 규칙의 모든 변수 가드는 하나의 공유 원본 치환 σ를 복호화한다. 조건/RHS에만 존재하는 변수를 빠뜨리지 않는 전제가 필수다. context-step의 모든 kind 가드와 안쪽 step는 전체 endpoint 순수성을 보장한다. 그 성공 증명은 conditional proof tree의 더 작은 자식으로만 참조해야 한다.

J 4.3은 이미 전체 유한 증명 트리 크기를 명시한다. 정식화할 때에는 root edge의 모든 JOIN 조건 양팔, 각 팔의 모든 edge 조건, context 내부 edge를 트리에 포함해야 한다. 단순 run 경로 길이를 척도로 삼으면 상호 자기 조건을 막지 못한다. A의 [보강 응답 §2](review-response.md)에 해당 inference-tree 정의를 적었으며 J에도 그대로 적용할 수 있다. 반대 원본→타깃 모의는 원본 증명 트리에 대한 별도 귀납으로 분리한다.

J는 원본 변수를 처음부터 `(S,n)`으로 정의하므로 고정 typed decode를 잡기 쉽다. D(vS(num(n)))=Z_(S,n)를 모든 peak/조건/추가 변수에 한 번만 정하면 동일 타깃 공통 후손 W를 원본의 동일한 u로 복호화할 수 있다. 각 팔에 ID 환경을 독립 재배정하는 방식은 허용하면 안 된다.

## 4. 전체 타깃 CR와 permanent skeleton 공격

J 4.5의 permanent skeleton 방향에 반례를 찾지 못했다. 다만 “유일하게 분해”를 명료하게 하려면 초기 hole 집합을 명시적으로 고정하는 것이 좋다.

- 초기 항에서 모든 `run(D)`와 성공 가능한 순수 query의 바깥쪽 최대 위치를 고른다. pure run의 정상형도 포함한다.
- query가 tt가 된 뒤나 run이 더 이상 움직이지 않게 된 뒤에도 처음 hole을 남긴다.
- 실제 root redex는 순수 데이터 인자를 가진 helper뿐이므로 proper subterm에 다른 redex가 없다.
- 각 hole 잔여값의 root는 query/run 또는 tt다. 어느 것도 유효 데이터가 아니므로 이를 proper subterm으로 포함하는 조상 helper는 영구히 활성화되지 않는다.
- 처음 hole과 무관한 위치는 그대로이고, 처음 성공 query였다면 이미 hole로 선택되었어야 한다. 실패 pure-data query는 내부가 고정되어 끝까지 실패한다.

따라서 모든 후손에서 동일 skeleton과 hole 위치가 유지된다. 각 query hole은 tt 하나로 합쳐지고, 각 pure-run hole은 source 전체 kind·열린 항 CR로 합쳐진다. 유한 hole별 경로를 같은 문맥에 올리면 전체 임의 타깃 fork의 JOIN을 얻는다. source 종료성·Newman의 보조정리는 필요 없다.

이것은 source→target 모의만 보인 뒤 target CR을 가정하는 비약이 아니다. 또한 전체 target의 임의 혼합 JOIN을 원본에 복호화한다는 과장도 아니다. 순수 run JOIN 복호화와 전체 혼합 영역의 성분별 CR는 다른 정리다.

## 5. 확인한 사례 설명 오류 두 곳

### 5.1 cat(a,nil)의 실패 원인

J §6 표에는 `cat(a,nil)`의 잘못된 Y:Text 대입을 isText(qnil)가 거부한다고 쓰여 있다. 공통 원본은:

```text
List<Text<Val; nil:List; a,b:Text
cat:Text Text→Text
cat(nil,Y:Text)→Y
cat(cons(X:Val,XS:List),Y:Text)→cons(X,cat(XS,Y))
```

그러므로 nil은 정적으로 Text이며 타깃에서 다음이 성립한다.

```text
isList(qnil) → tt
isText(qnil) → tt       (subsort 규칙에 의해)
```

`Y=nil`은 적법한 치환이다. `cat(a,nil)`가 막히는 실제 이유는 **첫 인자가 qa여서 qnil 또는 qcons 패턴 어느 것에도 맞지 않기 때문**이다. context 내부에서도 a,nil은 기약이다. 이 오류는 J frozen 스키마의 오류가 아니며, 그 스키마는 위 정적 술어와 pattern 차단을 정확히 구현한다.

### 5.2 f(g(a))에서 q까지는 두 단계

공통 원본 `g(a)→b; f(g(a))→p; f(b)→q`에서는:

```text
f(g(a)) → p
f(g(a)) → f(b) → q
```

J §6 표의 `run(qf(qg(qa)))→run(qp),run(qq)` 표기는 q쪽을 직접 한 단계처럼 읽으면 부정확하다. 정확한 타깃 경로는:

```text
run(qf(qg(qa))) → run(qp)
run(qf(qg(qa))) → run(qf(qb)) → run(qq)
```

step에는 추이 규칙이 없으므로 `step(qf(qg(qa)),qq)↓tt`가 이 규칙들만으로 직접 성립하지 않는다. JOIN/비합류 결론은 유지되며 경로 길이 표기만 바로잡으면 된다.

J는 두 사항을 확인하고 독립본을 보존한 후 별도 `J/review-GHI.md` errata에 정정하겠다고 전달했다. 본 검토에서 J 파일을 고치지 않았다.

## 6. 직접 가드 no-recovery fragment와 불가능성 주장

J가 일반 번역 불가능성을 주장하지 않는 것은 타당하다. 직접 전역 guard의 작은 반례는 그 번역 계열을 반박하며 모든 효과적 구문 해석기 번역의 불가능성을 뜻하지 않는다. 이 판단은 문헌 정리를 재사용한 것이 아니라 논리적 주장 범위 구분이다.

§7의 no-recovery는 의미상 충분히 강한 별도 전제다.

```text
t→R u ∧ u:S ⇒ t:S
```

이것을 모든 kind 문맥의 모든 source step에 요구하면 기존 `a:Val→c:A` split과 sort 회복 cat은 지원 범위 밖이다. 원본 규칙의 모든 적격 치환에서 LHS/RHS의 전체 sort profile이 같다면, 비과적재 선언의 typing은 자식 profile만 참조하므로 같은 profile이 바깥 kind 문맥에도 유지된다는 충분조건 논증은 타당하다. minimal B에서 p(z:B)→z를 허용한다는 예는 **minimal B**라는 제한이 필요하다. B에 하위 D가 있으면 z:D 치환에서 p(z)는 B/Val뿐인데 z는 D도 가져 profile 보존이 깨질 수 있다.

다만 직접 가드 fragment의 전체 target→source 증명은 독립적으로 남겨야 한다. source no-recovery를 target에서 생긴 임의 가짜 단계에 무전제 적용할 수 없다. 모든 변수 가드의 성공 순수성, guarded source-step 반영, membership 성공이 처음의 source 정적 타입으로 돌아감, 고정 열린 변수 decode를 유한 증명 트리로 함께 정리해야 한다. J 본문은 이를 방향으로 제시하며 정확한 독립 입력·전체 규칙·인증을 제공하지 않는다. 따라서 이 fragment를 frozen 전체 CR 동치와 같은 검토 통과 상태로 묶지 않는다.

J의 bare erasure 반례는 정확하다. `start→p(b),c; p(x:A)→c`, b:Val∉A에서 원본 p(b)는 기약이다. 무정렬 erasure의 p(b)→c는 부당하며 start peak를 가린다. extra variable 금지만으로 kind 영역의 전체 CR를 반영한다는 주장에 대한 실제 음성 증거다.

## 7. 범위와 외부 결과

이 검토는 J frozen scheme의 single-kind/finite-poset/no-overload/모든 변수 sort 가드/최소 유한 JOIN/무속성 1차 의미만 다룬다. 다중 kind·과적재·실제 IL exporter·fresh 변수 생성기·분석 전처리는 별도다. 특히 기존 unfold identity0 충돌은 추상 스키마에 자동 대입하지 않고 exporter fidelity 결함으로 분리해야 한다.

주 세션은 별도 service 결과와 수학적 기대의 충돌을 조사 중이라고 알렸다. A는 그 raw를 이 검토에서 재분석하지 않았고, checker 결함이나 원본 결함으로 확정하지 않는다. p± MAYBE/MAYBE도 정리 인증에 사용하지 않았다. 본문 전체 CR 동치는 수학적 증명 초안 및 반례 미발견 상태이며 외부 성공·기계 인증·제품 완료와 다르다.
