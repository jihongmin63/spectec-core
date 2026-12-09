# F의 C 검토 — profile 안정·추가변수 없음 정리

2026-11-29 KST. F/report.md와 독립 입력을 먼저 저장한 뒤 C/report.md 및
stable-recursive-positive/head-cover-negative/profile-loss-negative.ari를 읽었다.
새 외부 요청·checker·시뮬레이터 실행은 없다. 아래는 수작업 역상 논증과 반례다.

## 판정

**C가 실제로 적은 제한 정리의 반례는 찾지 못했다.** 단일 kind·유한 고정 서명·고유
arity/선언·모든 규칙 변수 LHS-bound·정확한 profile 동등·고정된 열린 변수 identity를
모두 유지하면 matching inversion, 순수 후손, 새 JOIN 복호화의 논증이 성립할 근거가 있다.
이 결론은 C의 재귀 바인더 머리 전개를 정당화하지 않는다. 그 입력은 명시적으로
추가변수 없음 전제 밖이며 C의 NO→YES 반례도 유효하다.

다만 제한 정리를 제품 계약으로 쓸 때 다음 사항은 생략할 수 없다.

## 1. matching inversion에 실제로 필요한 보조정리

`E_P(l)θ = EΓ(t)`라고 하자. 오른쪽은 선언 환경 Γ와 고정 변수 주입 ρ에 대한
**순수 항**이고, 매칭은 subject의 자유 변수를 고정하는 일방향 matching이다.
l은 비변수다. 따라서 l의 변수 x 출현은 어떤 원본 기호 f의 i번째 바로 아래에 있다.

- 패턴의 해당 f 라벨은 `f_[P1,…,Pn]`이며 i번째 성분은 선택한 Px다.
- 순수 subject의 같은 라벨은 실제 i번째 하위항의 profile을 기록한다.
- 두 라벨이 같은 타깃 기호라는 사실로 `PΓ(D(θ(x))) = Px`를 얻는다.
- 생성기의 `declSort(x)∈Px` 전제로 원본 치환 σ(x)=D(θ(x))가 선언 sort를 만족한다.
- 같은 x가 여러 번 등장하면 같은 target θ(x)를 매칭해야 하므로 반복 변수도 보존된다.

이 귀납에는 **각 규칙 변수의 출현 하나가 LHS 안에 실제로 존재**해야 한다.
RHS 변수만 LHS-bound라고 해석하면 조건 전용 변수에서 바로 실패한다.
또한 pattern의 변수 이름과 subject의 자유 변수 이름은 항상 rename-apart해야 한다.
타깃 unification으로 subject 변수까지 바꾸는 절차로 이 matching을 대체할 수 없다.

C의 전체 인자 profile 라벨은 이 증명을 지원한다. 출력 profile만 저장하면 부족하다.
예를 들어 A,B<S, `p:S→S`, `c:A,d:B`, 규칙 `p(x:A)→v:S`는 모든 적법한
인스턴스에서 root profile을 S로 유지한다. 그러나 p의 **출력** profile만 라벨하면
p(c)와 p(d)가 같은 pS 머리를 가지므로 타깃 pS(X) 규칙이 d에도 맞는다.
전체 인자 벡터는 pA와 pB로 이를 구분한다. 이는 C 실제 정리의 반례가 아니라
라벨 정보를 줄이는 구현상의 위험이다.

## 2. 열린 변수: 동작은 보존되지만 ρ/Γ를 분기별로 다시 고르면 안 됨

C의 `pb(Z_B)→Z_B,db`는 유효한 열린 비합류 증인이다. subject의 Z_B를
그냥 rigid target 변수로 두는 것은 **이 LHS-bound 제한**에서는 가능하다.
varB(ID) 같은 재화가 반드시 필요한 것은 아니다. parent profile 라벨이 타입
검사를 담당하고, source target 변수의 고정 주입이 identity를 담당하기 때문이다.

그렇지만 같은 텍스트 이름으로 서로 다른 원본 변수를 합쳐서는 안 된다.
정확한 작은 원본을 보자.

```text
S 하나; pick:S S→S
pick(x:S,y:S)→x
pick(x:S,y:S)→y
```

모든 항의 profile은 S이고 모든 규칙 변수는 LHS-bound다.
`pick(Z0:S,Z1:S)→Z0,Z1`의 서로 다른 기약 후손을, 만약 E(Z0)=E(Z1)=Z로
만들면 타깃의 같은 열린 시작항에서 반사적 JOIN으로 잘못 합친다. C는 주입을
명시했으므로 이 문제를 피한다. 이 예는 관계 보존에 주입이 필수라는 반례다.
전체 타깃의 다른 열린 항에도 pick 포크가 남을 수 있으므로, 이 한 예를 곧바로
전체 NO→YES 반례라고 부르지는 않는다.

D는 피크 두 팔과 공통 후손 전체에서 같은 ρ의 역함수를 사용해야 한다. 각 후손에서
별도로 알파 정규화하여 Z0와 Z1을 둘 다 첫 변수라고 이름 붙이는 것은 허용되지 않는다.
원본 변수의 **선언 sort**도 같은 Γ로 유지한다. B 변수가 Val 위치에 있다고
Val 변수로 새로 이름 붙이지 않는다.

빈 sort S의 `f:S→V; f(x:S)→a,b`에도 주의해야 한다. 유한 profile 분기 생성은
S가 ground-empty라는 이유로 S profile을 삭제하면 안 된다. `f_S(Z_S)`의 열린
포크가 남아야 한다. C의 “열린 변수도 profile에 포함” 명세는 이를 요구한다.
실제 열거기가 ground 생성자에서 도달한 profile만 수집하는 구현이라면 이 전제를
충족하지 않는다. F의 empty-open 입력은 이 오류를 따로 공격한다.

## 3. 모든 변수 LHS-bound를 빼면 재귀 sort 없이도 실패

C의 head-cover 반례보다 더 작은 경계가 있다.

```text
A,B<Val incomparable; a,b,c:A; d:B
 a→b
 a→c
 b→c if c↓x:B
```

모든 원본 규칙은 정확한 profile을 보존한다. B 항은 d 또는 열린 B 변수이고 모두
기약이므로 마지막 조건은 불가능하다. 원본은 a→b,c의 서로 다른 기약 결과로 NO다.

profile을 B로 선택해도 x가 LHS 어디에도 없으므로 일반 자유 타깃 변수 x를 제약할
부모 라벨이 없다. 타깃 `b→c if c↓x`는 **x=c**로 성립한다. 이제 a→b→c와 a→c가
합쳐지며 타깃은 이 작은 상수 계에서 YES다. sort 재귀도, 머리 전개도 필요 없다.

따라서 C의 정리는 `Vars(lhs) ⊇ Vars(rhs) ∪ Vars(모든 조건 양변)`를 정확히
요구해야 한다. “profile 안정”만으로 추가 변수의 실제 sort를 보장하지 못한다.
이 반례는 C의 제한 정리 밖이고 C의 실패 결론을 강화한다.

## 4. 순수 후손: root profile만 같은 것은 실제로 충분하되 양화가 강해야 함

원본 문맥 C에서 `PΓ(u)=PΓ(v)`이면 `PΓ(C[u])=PΓ(C[v])`다. 고유 선언의 profile
계산이 각 자식 profile만의 결정적 함수이기 때문이다. kind-only `∅`도 포함한다.
따라서 root rewrite 뒤 **밖에 있는 모든 조상 라벨**이 그대로 정확하다.
규칙 RHS 내부는 선택한 변수 profile로 새로 라벨했으므로 별도 논증이다.

그러나 `P(lσ)=P(rσ)`의 σ는 모든 적법한 **열린 치환**을 포함해야 한다.
예를 들어 `p:B→B; p(z:B)→z`는 B에 proper subsort가 없을 때 C 예처럼 안정적이다.
나중에 D<B가 추가되고 Z:D를 z에 치환하면

```text
P(p(Z:D))=↑B,   P(Z:D)=↑D
```

라서 정확한 동등이 깨진다. B ground 상수만 검사하면 놓친다. C는 모든 변수
profile 할당을 검사한다고 명시했으므로 현재는 안전하지만, 이 제한은 서명 확장에
닫혀 있지 않다. 선언 sort 하나만으로 stability를 검사하는 약화는 잘못이다.

profile 정확한 동등을 단순 포함으로 약화하면 C의 profile-loss 반례처럼 낡은
부모 라벨에서 잘못된 단계가 생긴다. C가 제공한 `pa(ca)→pa(db)→db`는 명확한
순수성 파괴 증인이고 반박할 점이 없다.

## 5. 새 JOIN 복호화는 “양쪽 모두 같은 순수 영역”을 요구

정리를 완성하는 데 필요한 구조를 더 명시하면 다음과 같다.

1. 실제 조건 유도 트리의 proper subtree에 대해 귀납한다. 조건 안의 전체
   target 축약 경로도 포함하며, 자기 조건을 높이 0에서 허용하지 않는다.
2. matching inversion으로 한 원본 σ를 얻고, 모든 규칙 항 q에 대해
   `E_P(q)θ = EΓ(qσ)`인 치환 보조정리를 적용한다. 모든 조건 변수도 LHS-bound라야 한다.
3. 조건의 target JOIN 양팔을 귀납적으로 원본 JOIN으로 복호화한다.
4. root RHS와 그 바깥 문맥의 profile 안정성으로 한 target 단계의 결과가 다시 순수하다.
5. 임의 유한 target 경로에 귀납하여 모든 후손이 같은 Γ/ρ 아래의 순수 코드임을 얻는다.
6. 두 순수 시작항의 target 공통 후손 w는 이 불변식상 순수다. D(w)가 한 원본 항이고,
   두 source 경로가 그 항에서 합쳐진다. 0단계 경로도 E의 주입성으로 처리한다.

이 논증은 단순히 “타깃 단계에서 라벨을 지우면 source 단계처럼 보인다”보다 강하다.
C의 제한 정리에는 이를 성립시키는 전제들이 실제로 들어 있다. 반대로 새 JOIN의
공통 후손에서 Γ를 새로 택하거나, 혼합항도 무조건 decode하면 결론이 성립하지 않는다.

전체 타깃의 임의 혼합항 `pb(ca)`는 source p(ca)의 번역 pa(ca)가 아니다.
그 혼합항의 축약을 source 단계라고 주장하지 않는 C의 구분은 정확하다.
전체 target YES가 있으면 순수 시작항의 target peak도 join하므로 source YES를
추론할 수 있다. source YES에서 전체 target YES로의 역방향은 이 논증으로 얻지 못한다.

## 최종 검토 범위

C 제한 정리의 정확한 전제 아래 새 의미 반례는 없다. 실제 구현 또는 완성된
형식 증명 검토를 수행한 것은 아니다. 보강할 사항은 matching inversion/
치환 보조정리의 명문화, 모든 조건 변수까지 LHS-bound인지의 검사, ground-empty
sort의 열린 profile 포함, 서명 확장 때의 정확한 stability 재검사다.
C의 재귀 추가변수·kind 소실 반례 및 작은 실제 축약 증인은 타당하다.
일반 JOIN·최소 유한 유도·임의 kind 문맥 의미는 유지된다.
