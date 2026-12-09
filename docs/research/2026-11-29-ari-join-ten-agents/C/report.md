# C: sort별 기호 특수화와 유한·재귀 sort의 경계

2026-11-29 KST. 기준 HEAD `2b913d6c032afd066f09c42a76ef9a21396b4b58`.
독립 1차 연구다. 다른 agent 보고는 읽지 않았다. 제품 구현·checker·시뮬레이터·웹 제출·AProVE 실행·git 변경을 하지 않았다.
ARI/COPS 입력 여섯 쌍과 이 보고서만 C 경로에 새로 작성했다.

## 결론과 상태

1. **추가 변수가 없고 모든 규칙이 정확한 정적 sort 집합을 보존한다면**, 유한 profile별 기호 특수화는 재귀 sort에도 적용된다. 순수 번역 항의 모든 후손과 새 JOIN의 역복호화에 대한 제한 정리를 아래에 명시한다.
2. **재귀 바인더의 유한 머리 전개는 실패한다.** `B = d | p(B) | 열린 B 변수`를 `d | pb(y) | vb(id)`로 펼치면 무정렬 `y=c:A`가 들어간다. 혼합항 `pb(c)→c`가 원본에는 없는 JOIN을 만들어 원본 NO를 타깃 YES로 숨긴다. 이 반례의 원본 규칙은 모두 profile을 정확히 보존한다. 따라서 profile 안정성만으로 추가 변수 문제까지 해결하지 못한다.
3. **profile이 바뀌는 규칙에 고정 라벨을 그대로 쓰면 실패한다.** 안쪽 축약 뒤 바깥 라벨이 낡으면 잘못된 sort 매칭이 발화한다. kind 회복·소실을 일반적으로 지원했다는 주장은 하지 않는다.

실제 외부 도구 판정은 **전부 미측정**이다. 아래 YES/NO는 명시한 작은 계의 논증상 기대값이며 CONFident 성공으로 세면 안 된다. 제출·실측은 주 세션 전용이다.

| 파일 접두사 | 원본 예상 | 타깃 예상 | 의미 |
|---|---:|---:|---|
| `stable-recursive-positive` | YES | YES | 제한 정리의 재귀 p 양성 |
| `stable-recursive-negative` | NO | NO | 규칙 하나 추가; 열린 변수 포크 |
| `head-cover-negative` | NO | YES | 유한 머리 전개의 건전성 반례 |
| `head-cover-positive` | YES | YES | 무조건 b→c 하나 추가 |
| `profile-loss-negative` | NO | YES | 낡은 라벨의 건전성 반례 |
| `profile-loss-positive` | YES | YES | 원본 p(db)→db 하나 추가 |

모든 `.ari`는 `(format CTRS join)`, `.cops`는 `(CONDITIONTYPE JOIN)`이다. 각 쌍의 규칙·조건 순서·변수 공유·arity는 동일하다. `negative`는 원본 의미의 음성 이름이며 타깃 NO를 뜻하지 않는다. `head-cover`/`profile-loss`는 성공 후보가 아닌 공격용 입력이다.

## 1. 정확한 profile 특수화: 제한 정리

전제는 유한 order-sorted 서명, 단일 kind, 각 연산자의 고유 arity 및 고유 선언, 과적재·AC·owise·전략 없음이다. 변수 선언 sort를 포함한 열린 항을 다룬다. 원본 LHS는 비변수이고, **규칙의 모든 변수는 LHS에 등장한다**. 조건은 대칭 JOIN 그대로다.

`P(t)={ S | Γ⊢t:S }`를 선언·subsort만으로 계산한다. kind-only 항의 profile은 `∅`이다. 고유 선언 `f:S1…Sn→S`에 대해 각 `Si∈Pi`이면 결과는 `↑S`, 그렇지 않으면 `∅`이다. 열린 변수 `Z:S`는 `P(Z)=↑S`다. 가능한 profile은 유한하다. 재귀 sort의 항 개수는 무한해도 profile 집합은 유한하다.

중요한 전제는 **정확한 동등** `P(lσ)=P(rσ)`다. 단순 sort 감소나 기존 sort의 보존 `P(lσ)⊆P(rσ)`는 충분하지 않다. 예컨대 `a:Val→c:A<Val`는 기존 Val을 잃지 않지만 `{Val}→{A,Val}`로 profile이 바뀐다. 여기서는 각 변수 profile 할당에 대해 좌우의 profile을 구문적으로 계산하여 같음을 요구한다. 조건이 실제로 성립하는 인스턴스만 골라 증명하는 더 약한 전제로 확대하지 않는다.

### 합성 규칙

각 `f`와 인자 profile 벡터 `P1…Pn`마다 서로 다른 타깃 기호 `f_[P1,…,Pn]`를 만든다. **출력 sort만 붙이지 않고 인자 profile 전체를 붙인다.** 비어 있는 profile도 포함한다. 상수는 그대로이되 선언상 profile을 알고 있다.

규칙 `l→r if s1↓t1 ∧ … ∧ sk↓tk`의 각 변수 `x:S`에 `S∈Px`인 profile을 하나 고른다. 그 선택으로 모든 복합항을 바닥부터 라벨하여 다음을 출력한다.

```text
E_P(l) → E_P(r) if E_P(s1)↓E_P(t1) ∧ … ∧ E_P(sk)↓E_P(tk)
```

변수 x는 모든 출현에서 **같은 타깃 변수 하나**로 남는다. ground 열거, 반복 변수 분리, JOIN 방향화, innermost 강제가 없다. 유한한 profile 할당만 나열한다.

### 순수 후손과 새 JOIN 반영

`E(t)`는 모든 라벨이 실제 자식 profile과 일치하는 순수 번역이다. 원본 열린 변수는 sort와 ID를 구분한 타깃 자유 변수로 주입하며, 규칙 변수는 매번 rename-apart한다. rewriting은 subject의 자유 변수를 서로 동일시하지 않는다.

순수 `E(t)`에서 특수화된 LHS가 맞으면 각 LHS 변수의 바로 위 연산자 라벨이 해당 치환항의 실제 profile을 정한다. 비변수 LHS와 `Vars(rule)⊆Vars(lhs)` 때문에 모든 변수는 순수 하위항으로 치환되고 선언 sort를 만족한다. 반복 출현은 동일한 하위항을 공유한다.

조건 유도 높이에 대한 상호 귀납으로 조건의 모든 타깃 후손은 순수 원본 후손이다. 타깃 공통 후손 `u` 역시 순수하며 라벨을 지운 `D(u)`가 원본 양변의 공통 후손이다. 따라서 새 JOIN을 원본 JOIN으로 복호화한다. 원본 단계의 모의는 같은 profile 분기를 고르면 성립한다.

RHS의 전체 profile이 LHS와 같으므로 바깥 문맥의 자식 profile도 변하지 않는다. 따라서 **바깥 라벨을 고칠 보조 규칙 없이** 문맥 전체가 계속 순수하다. 이 마지막 부분에 profile 정확한 동등 전제가 쓰인다.

이로부터 모든 원본 항의 축약 관계와 JOIN이 순수 영역에서 대응하고, **전체 타깃 합류 YES이면 원본 전체 합류 YES**가 따른다. 타깃의 임의 혼합항은 원본 치환이 아닐 수 있어 양방향 전체 합류 동치는 주장하지 않는다. 예컨대 타깃 `pb(ca)→ca`는 허용되지만 이 혼합항은 `E(p(ca))=pa(ca)`와 다르며 순수 항에서 도달하지 않는다.

조건에서 처음 등장하는 변수 하나라도 있으면 이 귀납은 적용되지 않는다. 그 변수는 LHS의 순수 하위항에서 오지 않기 때문이다. 또한 가변 sort를 새로 승인하는 라벨 수정은 이 정리에 포함하지 않는다.

## 2. 제한 정리의 유한 A + 재귀 B 예

정확한 원본 서명은 다음과 같다.

```text
A,B < Val; A와 B incomparable
ca:A; db:B; vv:Val; p:B→B
```

A의 ground 항은 ca 하나지만 열린 A 변수는 존재한다. B 항은 `p^n(db)` 또는 `p^n(Z:B)`로 무한하다. 네 profile을 A, B, V, K로 줄여 쓰며 각각 `↑A,↑B,↑Val,∅`다. `pa,pb,pv,pk`는 p의 **인자** profile A,B,V,K를 나타낸다. 잘못된 적용 `p(ca)`는 `pa(ca)`, `p(vv)`는 `pv(vv)`, `p(p(ca))`는 `pk(pa(ca))`다.

양성 원본 규칙은 아래 하나다. 뒤 조건은 모두 reflexive JOIN이라 항상 성립한다. 입력에서 모든 inert signature 기호까지 ARI/COPS에 명시하려고 원본과 번역에 동일하게 넣었다. 별도 checker나 semantic guard가 아니다.

```text
p(z:B) → z
  if ca↓ca ∧ db↓db ∧ p(ca)↓p(ca)
     ∧ p(vv)↓p(vv) ∧ p(p(ca))↓p(p(ca))
```

정확한 타깃은 `stable-recursive-positive.ari`의 규칙 하나다.

```text
pb(x) → x
  if ca↓ca ∧ db↓db ∧ pa(ca)↓pa(ca)
     ∧ pv(vv)↓pv(vv) ∧ pk(pa(ca))↓pk(pa(ca))
```

타깃 조건은 항상 성립하므로 관계는 `pb(x)→x`와 같다. 모든 항에서 pb 머리를 지우는 유일 정규형이 있고 종료하므로 전체 YES다. 원본의 `p(Z:B)→Z` 및 `p^n(db)→*db`를 보존한다. `p(ca)`와 `p(Z:A)`는 각각 `pa(ca),pa(Z_A)`이며 기약이다. `Z_A`와 `Z_B`를 같은 ID로 합치지 않는다.

음성에는 원본 `p(z:B)→db`, 타깃 `pb(x)→db`를 각각 하나 추가한다. 원본 `p(Z:B)→Z`와 `p(Z:B)→db`의 두 기약 후손은 다르다. 타깃도 `pb(Z_B)→Z_B,db`로 NO다. ground db만 확인하면 놓치는 **열린 identity 증인**이다.

임의 보조 항 `tt,isB(db),run(db),vb(tt)`를 pb 인자에 넣으면 타깃 collapsing rule은 적용될 수 있다. 제한 정리는 이를 적법한 원본 B 치환으로 선언하지 않는다. 해당 항들이 순수 시작항의 하위항으로 유입되지 않는다는 `Vars(rule)⊆Vars(lhs)` 불변식을 쓴다. 이 차이를 숨긴 전체 관계 동치 주장은 하지 않는다.

## 3. 재귀 바인더 머리 전개의 실제 실패

이번 반례는 모든 원본 규칙이 정확한 profile을 보존한다. 따라서 실패 원인은 동적 sort 변경이 아니라 **추가 변수의 재귀 tail**이다.

```text
A,B < Val; A와 B incomparable
 a,b,c:A; d:B; v:Val; p:B→B
 p(z:B)→z
 a→b
 a→c
 b→c if c↓x:B
```

파일의 p 규칙에는 위 예와 같은 inert signature 보존용 reflexive 조건 `d↓d,p(c)↓p(c),p(v)↓p(v),p(p(c))↓p(p(c))`가 있다. 이 조건은 축약 관계를 바꾸지 않는다.

정적 B 언어는 `d | p(B) | Z:B`다. 모든 B 항의 후손은 B이며 c:A와 다르다. 특히 `p^n(d)→*d`, `p^n(Z:B)→*Z`이고 c와 JOIN할 수 없다. 따라서 b는 기약이고 a의 `b,c`가 원본 NO 증인이다. 양성은 **무조건 b→c 하나만 추가**하며 이 fork가 닫힌다. B 축약과 A의 다이아몬드는 서로 sort가 보존되며 p의 kind 문맥에서도 같은 유일 정규형을 준다.

실패하는 특수화는 바인더 B를 한 층 전개해 다음 세 규칙을 만든다.

```text
b→c if c↓d
b→c if c↓pb(y)
b→c if c↓vb(i) ∧ idok(i)↓tt
```

`vb(idz),vb(ids(idz)),…`는 서로 다른 열린 B 변수 ID 코드다. 해당 가지를 버린 ground-only 반례가 아니다. ID 규칙은 `idok(idz)→tt`, `idok(ids(i))→tt if idok(i)↓tt`다. ID 하위항 공격까지 이 술어가 일반적으로 차단한다는 주장은 하지 않는다. 여기서는 vb 머리가 c로 변하지 않으므로 해당 가지는 실패한다.

**실제 타깃 조건 증인**은 `y=c`다.

```text
pb(c) → c
c ↓ pb(c)     (공통 후손 c)
b → c        (두 번째 전개 규칙)
a → b → c  와  a → c
```

`pb(c)`는 정적 B 원본 항의 번역이 아니다. `E(p(c))`는 pa(c)이며 원본 p(c)는 p 규칙에 맞지 않는다. 타깃 새 JOIN이 조건에서 혼합항을 받아들여 원본 비합류를 실제로 숨긴다. 동일 변수를 여러 조건에서 공유하는 것만으로 이 문제는 사라지지 않는다.

타깃 전체는 논증상 YES다. b 조건규칙의 RHS는 언제나 c이고 위 증인으로 b→c는 항상 가능한 단계다. 나머지 관계는 pb 머리 제거, a/b→c, ID 승인이다. 임의 항을 먼저 하위항별로 정규화하고 `pb(t)`를 t로, a/b를 c로, `idok(t)`를 정규화된 t가 `ids^n(idz)`일 때에만 tt로 보내는 함수 N을 정의할 수 있다. 유한 조건 유도 높이에 대한 귀납으로 모든 단계가 N을 보존하며, 모든 항은 N까지 축약한다. 이는 새 실행 checker가 아닌 이 작은 계의 손 증명이다. 양성에 b→c를 명시해도 관계는 같다.

깊이 k에서도 동일하다. 바인더 분기를 유한 깊이까지 전개하고 마지막 재귀 tail을 무정렬 y로 두면 `pb^k(c)→*c`이므로 c와 JOIN한다. 열린 ID 가지는 이 공격을 차단하지 못한다. 무한 ground 열거도 유한 입력이 아니고 열린 변수를 빠뜨린다. 재귀 tail에 진짜 정적 언어 제약이 필요하며, 축약 가능한 일반 membership JOIN 가드로 대체하면 기존 split-witness 문제가 돌아온다.

## 4. kind 소실: 낡은 profile 라벨 반례

정확한 원본 서명과 음성 규칙은 다음과 같다.

```text
A,B < Val; A와 B incomparable
ca:A; db:B; vv:Val; p:A→A
ca→db
p(z:A)→z
  if db↓db ∧ p(db)↓p(db) ∧ p(vv)↓p(vv)
     ∧ p(p(db))↓p(p(db))
```

다시 reflexive 조건은 항등이다. 이번 p의 허용 인자 profile은 A다. 원본 증인은 다음과 같다.

```text
p(ca) → ca → db
p(ca) → p(db)
```

db와 p(db)는 기약이다. p(db)는 kind는 맞지만 sort가 없다. 따라서 원본 NO다. 고정 라벨 타깃은 `ca→db`, `pa(x)→x`이며 다음처럼 잘못 닫힌다.

```text
pa(ca) → ca → db
pa(ca) → pa(db) → db
```

`pa(db)`는 순수 번역이 아니다. 현재 항 p(db)의 올바른 번역은 `pb(db)`다. 안쪽 ca→db 후 부모 pa가 낡았고, 그 낡은 라벨이 잘못된 A 치환을 허용한다. 타깃의 두 실제 규칙은 조건을 지우면 orthogonal terminating TRS이므로 전체 YES다.

양성은 원본 `p(db)→db`, 타깃 `pb(db)→db` 하나를 더한다. 원본은 모든 `p^n(ca),p^n(db)`가 db로, `p^n(Z:A)`가 Z로 축약한다. vv/다른 선언 변수 위의 p 문맥은 기약이다. 유일 정규형이 있고 종료하므로 YES다. 타깃도 전체 YES다.

이 반례는 kind 회복·소실에서 단순 고정 특수화가 지원 불가함을 보여준다. 부모 라벨을 바꾸는 규칙을 추가하려면 변경 전 낡은 라벨로 원본 규칙이 먼저 발화하지 못한다는 별도 불변식이 필요하다. 라벨 수정 전 innermost를 강제하는 것은 공통 의미에서 제외된다.

공통 cat/cons의 회복 `cons(a,cat(cons(b,nil),nil))→*cons(a,cons(b,nil))`와 실패 `cons(a,cat(a,nil))`도 같은 경계에 있다. `cat(nil,nil):Text→nil:List`는 기존 Text/Val을 보존할 수 있지만 profile에 List가 새로 생기므로 이 제한 정리를 위반한다. 이 둘의 kind 문맥 축약이나 기존 전체 계 NO 증인을 부정하지 않는다. 이번 C 파일은 cat/cons를 해결한 입력이 아니다.

## 검증 및 남은 의무

기존 `probe.py`의 `convert`와 `parse_ari`, 기존 `audit.py`의 `parse_term` 함수만 구문 감사에 재사용했다. 새 semantic checker/시뮬레이터는 없다. 별도 COPS 파싱 결과와 ARI AST의 모든 규칙·조건·변수 출현을 비교하고, 사용 함수 arity 집합이 선언과 같음을 확인한다. 미사용 선언이 없다. 외부 요청·도구 판정·wall time은 없다.

일반 지원은 아직 없다. 추가 변수용 재귀 언어 제약, 혼합항 대입, kind 변화 때 원자적인 올바른 라벨 회복, 모든 타깃 후손 역복호화의 조합이 남았다. 제한 정리와 작은 반례를 제품 YES 승격이나 실제 사양 지원으로 확대하지 않는다. 기존 유한 A 직접 치환과는 일부 겹치지만, 여기서는 재귀 B의 LHS-bound profile 특수화 정리 및 재귀 추가 변수의 혼합항 JOIN 공격을 분리했다. frozen 코드/step의 일반 번역을 다시 구현하거나 검증했다고 주장하지 않는다.

구문 감사 실측: 2026-11-29 15:45 KST, exit 0. 여섯 ARI/COPS 쌍의 독립 COPS AST 비교·정확한 arity·세 단일 규칙 대조가 모두 통과했다. 규칙 수는 head-cover 8/9, profile-loss 2/3, stable-recursive 1/2다. 이 검사는 합류성 판정이 아니다.
