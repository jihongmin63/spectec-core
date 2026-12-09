# A — D·I 교차 검토에 대한 보강 응답

작성 2026-11-29T16:09:56.061437+09:00. [D/review-A.md](../D/review-A.md), [I/review-A-B.md](../I/review-A-B.md)를 읽고 작성했다. 기존 `A/report.md`와 입력·감사는 수정하지 않았다. 이 파일은 원본의 single-kind/no-overload 지원 범위를 유지하는 추상 정리 보강이며 제품 구현이나 형식 인증이 아니다.

## 1. 고정된 가산 typed-variable 복호화

각 sort S에 대해 **서로소인 가산 무한 원본 변수 공급**을 한 번 고정한다.

```text
V_S = { Z_(S,0), Z_(S,1), ... }; Z_(S,n)의 선언 sort는 S
N_n = isu^n(iz)
D(varS(N_n)) = Z_(S,n)
D(qf(c1,...,ck)) = f(D(c1),...,D(ck))
```

D는 유효 ground object 코드 C 전체에 정의되는 단일 함수다. 한 peak의 두 팔, 모든 조건 증명의 양팔, extra-variable 치환, 서로 다른 혼합 항 hole에서 **같은 D를 끝까지 사용**한다. 각 edge나 JOIN 팔에서 ID를 재선택하지 않는다. `varA(iz)`와 `varB(iz)`는 각각 `Z_(A,0)`와 `Z_(B,0)`로 복호화되며 다른 변수다. `Z_(A,0)`가 Val 위치에서 사용되어도 그 코드는 항상 `varA(iz)`이고 `varVal(iz)`로 바뀌지 않는다.

원본 변수 명칭이 다른 경우 선언 sort를 보존하는 전역 변수 rename을 사용한다. 표준적인 sort별 가산 무한 변수 공급을 전제하면 V_S와의 bijection을 처음부터 고를 수 있다. 또는 고려하는 유한 peak·유한 조건 유도 전체의 변수에 하나의 sort 보존 주입을 잡고, 추가 원본 JOIN에서 필요한 변수까지 같은 주입을 연장한다. 각 팔별로 독립 주입을 새로 고르는 방법은 쓰지 않는다. 규칙 적용·정적 typing·유한 JOIN은 sort 보존 rename에 equivariant하다: rename은 연산자 구조와 변수 반복을 보존하고, 치환 σ는 rename에 공액한 치환으로 옮겨지며, 각 유한 조건 증명도 그대로 옮겨진다.

canonical 원본 변수 공급 위의 Q는 D의 역이다. 규칙의 schematic 변수는 이 object 변수들과 구분한다. `Q_rule(x)=x`는 타깃 메타변수이고 `Q(Z_(S,n))=varS(N_n)`는 ground object 코드다. 성공한 source-rule step의 모든 메타변수 값은 정적 가드를 통해 하나의 C 원소가 된다. 원본 치환은 `σ(x)=D(τ(x))`로 **한 번** 정의한다. 조건 전용/RHS 전용 변수도 같은 정의를 쓰며, 한 조건의 증인을 얻을 때 σ를 다시 고르지 않는다.

source rewrite에 의해 새 object 변수가 도입되어도 가산 공급과 D는 이미 그 변수를 포함한다. 두 hole에서 같은 코드가 나타나면 언제나 같은 원본 변수를 뜻한다. hole별로 서로 다른 축약 경로를 고르는 것은 object-variable identity를 재정의하는 일이 아니다.

## 2. 유한 조건 증명 트리와 엄격한 척도

타깃 관계는 다음 판단의 **최소 유한 유도**로 정의한다. 각 root edge의 조건은 oracle 호출이 아니라 아래 Join 증명들을 자식으로 갖는다.

```text
Root_r,τ(J1,...,Jm) : lτ → rτ
Ctx_C(E)           : C[u] → C[v]            (E : u→v)
Nil_u              : u →* u
Cons(E,P)          : u →* w                (E:u→v, P:v→*w)
Join(P,Q)          : u ↓ v                 (P:u→*w, Q:v→*w)
```

`Root_r,τ`의 J_i는 실제 규칙 조건 `siτ↓tiτ`의 양쪽 경로를 포함한다. Ctx의 내부 edge와 그 조건 증명도 트리에 포함한다. 각 노드는 크기에 1을 더하고 모든 자식 크기를 합한다. 따라서 edge 조건의 Join, Join 양쪽 Path, Path의 각 Edge와 그 Edge 조건, 문맥 내부 Edge는 모두 해당 바깥 판단의 **엄격히 작은 진부분 트리**다. 공유 subproof가 있더라도 유한 트리로 펼쳐 세면 된다. 원본 관계도 같은 방식으로 원본 정적 치환과 문맥을 사용해 정의한다.

### 2.1 타깃 성공 → 원본 복호화

다음 네 종류를 이 전체 트리 크기로 동시에 귀납한다.

```text
Static: P(u)↓tt             (P=idok,kind,isS)
Step:   step(u,v)↓tt
Path:   run(Q(s))→*w
Join:   run(Q(s))↓run(Q(t))
```

고정성 `u→*d∈C∪N ⇒ u=d`는 이 귀납 **전에** 순수하게 RHS 머리로 증명한다. 모든 RHS는 tt/run 머리이며 유효 C∪N의 어느 위치에도 이 머리가 없다. 데이터로 끝나는 경로의 마지막 비자명한 edge가 있을 수 없다. 이 보조정리는 Static/Step의 성공성을 미리 가정하지 않는다.

- **Static.** tt가 기약이므로 query root를 제거하는 edge가 있어야 한다. 그 edge의 조건 Static 증명들은 주어진 성공 Join 트리보다 작다. 귀납으로 root 발화 시 최종 인자가 올바른 ID/코드임을 얻고, 고정성으로 그 이전 내부 축약을 제거한다. 따라서 처음 인자부터 같은 데이터였다. 선언·subsort 조건은 원래 정적 typing을 정확히 복호화한다.
- **Step.** 최종 `step→tt` root edge를 택한다. source-rule 가지에서는 모든 메타변수 sort 가드의 작은 증명으로 τ(x)∈C를 얻어 위 고정 D로 σ를 정의한다. 원본 조건에 해당하는 run Join 증명 역시 더 작으므로 Join 귀납으로 원본 조건을 얻는다. context 가지에서는 더 작은 Step 증명으로 hole endpoint를, 다른 인자의 더 작은 kind 증명으로 sibling 코드를 얻는다. 최종 전체 endpoint가 C이므로 고정성에 의해 query root 발화 전의 endpoint 내부 축약도 불가능했다. 따라서 처음부터 u=Q(s),v=Q(t)이고 s→t다.
- **Path.** Nil은 즉시 성립한다. Cons의 첫 edge에서 순수 Q(s) 내부는 기약이므로 실제 redex는 run root뿐이다. 그 edge의 조건 Step 증명은 Path 전체보다 작다. 따라서 결과 인자는 Q(s')이고 s→s'다. 나머지 Path도 작은 자식이므로 귀납을 적용해 이어 붙인다. 임의 보조 항인 extra y는 이 작은 Step 성공 증명을 통과하지 못한다.
- **Join.** 두 Path 자식은 Join 전체보다 작다. 양팔을 복호화하면 동일 타깃 후손 w가 각각 run(Q(u)), run(Q(v))다. D/Q가 처음부터 고정되고 Q가 주입적이므로 u=v이며 원본 JOIN이다.

상호 의존은 Step→Join→Path→Step이지만 매 이동이 **전체 유한 트리의 자식**으로 내려간다. run 경로 길이만이나 문맥 깊이만으로는 이 엄격 감소를 주장하지 않는다. `a→b if c↓d; c→d if a↓b` 같은 상호 자기 조건도 유한 트리 없이는 성공을 만들 수 없다.

### 2.2 원본 → 타깃 모의는 별도 귀납

원본 유한 조건 증명 트리 크기에 대해 별도로 귀납한다. 원본 root edge의 조건 Join은 작은 자식이므로 각각 타깃 run Join으로 모의한다. 원본 치환값의 유한 typing tree를 정적 query 증명으로 직접 옮긴다. 이는 타깃 증명 크기를 원본 크기와 수치상 비교하는 주장이 아니라 유한 typing 증명을 구성하는 과정이다. 그 증명들과 작은 조건 모의를 source-rule step 규칙에 붙인다.

원본 Ctx edge는 작은 내부 Edge를 step 성공으로 모의한 뒤 원본 문맥의 각 연산자 위치에 대해 컴파일된 step-context 규칙을 사용한다. sibling는 kind 코드이므로 선언 input sort 없이 kind 증명을 붙일 수 있다. 유한 문맥 shell을 따라 유한 번 구성한다. 마지막 generic run 규칙으로 원본 edge를 run edge로 모의하고 Path/Join을 조합한다.

따라서 source→target과 target→source를 서로 기대어 iff를 선언하지 않고 각 방향을 독립 구성한 뒤 결합한다.

## 3. 초기 permanent holes와 고정 skeleton

임의의 열린·혼합 타깃 항 t를 고정한다. C는 모든 q/var 부분이 재귀적으로 올바르고 varS의 payload가 N인 **유효 object ground 코드**이며, 단순히 q 머리를 가졌다는 조건이 아니다.

다음 component 집합을 수학적으로 정의한다.

```text
Run components = { run(c) | c∈C }                    (기약 run도 포함)
Successful queries =
  { idok(n) | n∈N }
  ∪ { kind(c) | c∈C }
  ∪ { isS(c) | c∈C, D(c):S }
  ∪ { step(c,d) | c,d∈C, D(c)→R D(d) }
```

successful은 정해진 최소 유한 관계에서 실제 성공 유도가 존재한다는 의미다. 시뮬레이터가 앞으로 답을 발견한다는 뜻이 아니며 이 분해의 계산 가능성은 필요 없다. 2절 성공 분류와 모의 때문에 위 집합은 정확하다. 실패하는 pure-data query는 영원히 기약이므로 skeleton에 남겨도 된다.

t의 이 집합에 속하는 부분항 중 **바깥쪽 최대 부분항**의 위치 p1,...,pk를 처음 한 번 고른다. 위치 접두사 순서로는 최소 위치다. 각 component의 proper subterm은 기약 데이터이므로 component끼리 중첩될 수 없어 사실 이 위치들은 자동으로 prefix-free다. 이들을 구멍으로 바꿔 하나의 유한 skeleton K를 고정한다.

```text
t = K[h1,...,hk]
```

hole은 redex의 동적 목록이 아니라 **영구 위치 표지**다. query가 tt로 바뀐 후에도 그 자리는 hole이다. run이 원본 normal form에 도달해 더 축약되지 않아도 hole이다. 처음부터 기약인 run(c)도 hole로 둔다. 각 hole의 잔여값은 다음 집합에만 있다.

```text
query hole: 최초 query 또는 tt
run hole:   run(c') where c'∈C and D(c)→R*D(c')
```

### 3.1 바깥 skeleton의 영구 불변

한 edge마다 다음을 확인하여 모든 유한 후손에 귀납한다.

1. hole 안에서는 data 인자가 기약이다. query는 root에서 tt로만 바뀌고, run은 root에서 순수 run으로만 바뀐다. hole의 proper descendant에서 실제 edge가 발생하지 않는다.
2. hole의 strict ancestor가 실제 redex가 되려면 성공 root 분류에 의해 모든 query/run 인자가 유효 데이터여야 한다. 그러나 그 인자에는 hole 잔여값의 tt 또는 run/query 보조 머리가 proper subterm으로 남는다. 유효 데이터는 이 머리를 어느 위치에도 허용하지 않는다. 따라서 조상 활성화가 불가능하다. 초기 query가 tt로 사라져도 tt 자체가 여전히 비데이터 장벽이다.
3. 어떤 hole도 포함하지 않는 바깥 위치는 처음부터 그대로다. 거기서 root edge가 가능하다면 성공 분류상 처음부터 component였어야 하므로 초기 최대 hole 선택과 모순이다. 실패 pure-data query처럼 처음부터 불가능한 root는 변하지 않아 끝까지 불가능하다.

따라서 모든 후손은 **같은 K와 같은 p_i**를 사용해 `K[h1',...,hk']`로 표현된다. 매 시점 redex를 다시 찾아 skeleton을 재선택하지 않는다. 이는 비종료 원본에도 적용된다. Newman/종료성을 사용하지 않는다.

### 3.2 전체 타깃 confluence

`CR(R)`를 가정하고 t의 임의 유한 fork를 택한다. 두 팔 모두 위 동일 K와 동일 hole을 갖는다. query hole은 양쪽에서 tt로 합친다. run hole의 양쪽 잔여값은 같은 원본 D(c)의 후손이므로 CR(R)가 주는 하나의 원본 공통 후손 u를 **고정 D/Q로** 다시 run(Q(u))에 옮긴다. 추가 변수가 도입되어도 변수 공급은 이미 고정되어 있다. 유한한 prefix-free hole들의 경로를 차례로 같은 K에 올리면 전체 fork가 합쳐진다.

이로써 정확한 relational scheme에서 `CR(R)⇒CR(T)`를 얻는다. 반대 `CR(T)⇒CR(R)`는 모든 원본 peak의 run 모의와 순수 run Join 복호화다. 이 정리는 전체 kind·열린 원본 항 및 임의 혼합·열린 타깃 항에 관한 **지원 전제 아래의 수학 증명 초안**이다. 성공 query(data)가 아닌 임의 혼합 target Join 전체를 원본 JOIN으로 복호화한다는 정리는 아니다.

## 4. 추상 정리와 실제 exporter 오류를 분리

I가 제시한 `unfold.py`의 `identity0` 충돌은 실제 emitter의 알파 동치 불변성 실패다. 원본 `f(identity0:B)→a if c↓x:A`를 전개하면서 기존 B 메타변수 identity0를 새 variable-ID placeholder와 합치면 `isB(identity0)`와 `idok(identity0)`를 동시에 요구하여 원래 feasible 가지를 삭제한다. `f(u:B)`로 이름만 바꾼 원본과 다른 타깃을 만드는 오류다.

여기 정리의 generic relational root-step은 원본 identity0:B에 `isB(identity0)`만 붙이고, 조건 변수 x:A에는 `isA(x)`만 붙인다. 이 원본 변수에 idok를 붙이는 규칙이 없다. ID placeholder가 있는 정적 varS 규칙의 메타변수는 **그 규칙 내부의 별도 scope**다. 전개나 대입 생성으로 한 규칙에 새 메타변수를 삽입한다면 기존 모든 변수와 fresh해야 하지만, 추상 정리는 기존 unfold 구현이 이를 지켰다고 보장하지 않는다.

그러므로 I의 실제 반례는 추상 정리의 반례로 합치지 않고, 정리와 exporter를 연결하기 위한 별도 fidelity 의무로 유지한다. 기존 exporter/생성기를 수정하거나 정상으로 인증하지 않았다. 작은 p 전용 수요 제한 또한 정확한 16/17규칙 입력의 별도 논증이며 임의 pruning 정리와 다르다.

## 5. 새 웹 결과와 남은 지위

주 세션이 저장한 새 p 입력의 metadata를 읽기 전용으로 확인했다.

| 입력 | 예산 | 실제 최상위 라벨 | raw/의미 한계 |
|---|---:|---|---|
| [p 양성](../web/05-frozen-p-positive/result.json) | 120초 | MAYBE | 5바이트, JOIN echo 없음, 명시적 TIMEOUT 아님 |
| [p 음성](../web/06-frozen-p-negative/result.json) | 120초 | MAYBE | 5바이트, JOIN echo 없음, 명시적 TIMEOUT 아님 |

원본/타깃 수학적 기대 YES/NO와 실제 도구 MAYBE/MAYBE를 별도 유지한다. 두 결과는 일반 정리를 인증하지 않으며, 입력 수용·작은 대조 성공도 입증하지 않는다. wall time이 약 136초라는 이유로 TIMEOUT으로 재분류하지 않는다. 기존 독립본의 작성 당시 NOT-RUN 표시는 그대로 보존하고 이 후속 파일에서 새 정보를 적는다. UNVERIFIED-TOOL과 원본 자동 YES 금지 정책은 유지한다.

D·I는 정확한 relational 전제에서 반례를 찾지 못했으나 독립 형식 인증을 한 것은 아니다. 본 응답은 고정 복호화, 모든 조건을 포함한 유한 증명 척도, 초기 permanent holes를 명문화했다. single-kind/no-overload 이외 일반화, 기존 emitter fidelity, 실용 checker 성공은 여전히 별도 의무다. 새 외부 요청·새 검사기·제품 구현은 하지 않았다.
