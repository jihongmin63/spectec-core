# I · 독립 적대적 최소 반례 탐색

작성: 2026-11-29T16:02:55.773023+09:00. HEAD `2b913d6c032afd066f09c42a76ef9a21396b4b58`.
이 문서는 다른 신규 agent 보고서를 읽기 **전에** 저장했다. 이후 교차 검토는 별도 파일로 남긴다.

## 결론과 증거 수준

1. **기존 `unfold.py`의 실제 이름 충돌 반례를 찾았다.** 원본 변수 `identity0:B`를 생성 ID로 오인하여 `idok(identity0)`를 덧붙인다. 알파 동치 원본 두 개가 서로 다른 관계로 번역된다. 아래에는 정확한 원본과 생성 결과, `f(d)`의 사라진 가지를 적었다.
2. 완전한 frozen 스키마의 순수 `run(Q(t))` JOIN을 잘못 합치는 새로운 반례는 아직 찾지 못했다. 이는 정리 인증이 아니다. 보조 항 공격의 실패는 아래의 명시한 신선성·문법 전제에 의존한다.
3. 자기 조건의 변형인 **두 규칙의 상호 순환** 음성/양성 쌍을 보존했다. 유한 조건 유도에서는 음성 NO이며, 무조건 다리 한 개를 추가하면 양성 YES다. 웹 실행은 주 세션에 맡겼고 이 agent는 외부 제출하지 않았다.
4. 모든 타깃 항이 복호화된다는 주장은 거짓이다. 실제 혼합 항 `run(qp(isB(qd))) → run(qp(tt))`는 원본 코드가 아니다. 완전한 frozen의 전체 타깃 합류를 논하려면 순수 시작항 반영과 별도로 이런 영역을 처리해야 한다.

판정의 `YES/NO`는 아래에서 별도로 명시하지 않는 한 **수학적 기대값/수동 유한 증인**이다. 새 외부 도구 판정이나 자체 checker 실행 결과가 아니다. 새로운 checker/시뮬레이터는 작성하지 않았다. 기존 생성기 `emit/unfold`와 기존 문법 변환기 `probe.convert`만 재사용했다.

## 0. 공격 대상으로 고정한 번역

단일 kind, 유한 비과적재 서명, 고유 arity를 가정한다. 원본 함수 `f`의 코드 `qf`, 변수 코드 `varS`, ID 생성자 `iz/isu`, 보조 기호 `tt,idok,isS,kind,step,run`은 서로 구별되고 원본 기호·변수와 충돌하지 않아야 한다.

```text
idok(iz) → tt
idok(isu(i)) → tt if idok(i) ↓ tt
isS(varS(i)) → tt if idok(i) ↓ tt
kind(varS(i)) → tt if idok(i) ↓ tt
isResult(qf(x1,...,xn)) → tt if ∧ isArgj(xj) ↓ tt
kind(qf(x1,...,xn)) → tt if ∧ kind(xj) ↓ tt
isSuper(x) → tt if isSub(x) ↓ tt

step(Q(l),Q(r)) → tt
  if ∧ isSx(x) ↓ tt ∧ ∧ run(Q(sj)) ↓ run(Q(tj))
run(Q(l)) → run(Q(r))  [규칙별 전개형: 같은 조건]

step(qf(...,x,...),qf(...,y,...)) → tt
  if step(x,y) ↓ tt ∧ 다른 모든 인자의 kind ↓ tt
run(qf(...,x,...)) → run(qf(...,y,...))  [같은 조건]
```

관계형 대안은 `run(x)→run(y) if step(x,y)↓tt`다. 원본 JOIN은 대칭 공통 후손이며 유한 최소 유도다. 모든 조건/RHS의 동일 변수는 한 번의 같은 치환을 공유한다. 단, **같은 항의 두 출현이 축약되는 경로까지 같아야 한다는 의미는 아니다.**

## 1. 실제 성공 공격: 생성 ID 탐지를 원본 변수명과 충돌시키기

### 정확한 원본

```text
A < Val; B < Val; A,B incomparable
c : A; d : B; a,b : Val; f : B → Val

r1: f(identity0:B) → a  if c ↓ x:A
r2: f(z:B)         → b
```

`x`는 r1의 추가 변수이며 `identity0`는 **원본 B 항 변수**다. 원본에서 `x=c`를 택하면 조건은 0회/0회로 참이다.

```text
f(d) →r1 a       [identity0=d, x=c]
f(d) →r2 b       [z=d]
```

`a,b`는 기약이고 다르므로 원본 NO. 원본 변수 `identity0`를 `u`로만 바꾸면 알파 동치이며 같은 NO다. 열린 `f(Z:B)`에서도 두 규칙은 동일하게 발화한다.

### 공격 대상의 정확한 코드

기존 파일 `docs/research/frozen-join-translation-experiments/unfold.py`는 새 열린 가지를 `identity0`, `identity1`, … 이름으로 만들고, 마지막에 각 run/step 행 전체에 대해 다음을 수행한다.

```python
ids = sorted(set(re.findall(r'\bidentity\d+\b', line)))
if ids:
    line = line[:-1] + ''.join(' (= (idok '+i+') tt)' for i in ids) + ')'
```

`identities` 메타데이터가 아니라 문자열만 검사하므로 원본 변수명에도 적용된다. 실제 기존 함수를 import하여 실행한 결과를 `alpha-identity0.ari`에 보존했다. 핵심 규칙은 다음과 같다.

```lisp
(rule (run (qf identity0)) (run qa)
  (= (isB identity0) tt)
  (= (run qc) (run qc))
  (= (idok identity0) tt))
(rule (run (qf identity0)) (run qa)
  (= (isB identity0) tt)
  (= (run qc) (run (varA identity0)))
  (= (idok identity0) tt))
(rule (run (qf z)) (run qb) (= (isB z) tt))
```

첫 규칙에 `identity0=qd`를 넣으면 `isB(qd)→tt`지만 `idok(qd)`는 기약이다. 따라서 원본의 `f(d)→a`가 사라진다. 둘째 열린 가지도 같은 충돌과 잘못된 결합을 가진다.

이 서명에서 `isB(t)↓tt`가 가능한 t는 정확히 `qd` 또는 `varB(isu^n(iz))`다. 반면 `idok(t)↓tt`가 가능한 t는 정확히 `isu^n(iz)`다. 두 문법은 disjoint이므로 **임의 보조 항/혼합 항 치환도 이 두 가드를 동시에 만족시키지 못한다.** 따라서 qa로 가는 r1의 모든 생성 run/step 규칙은 불가능하다.

`alpha-u.ari`에서는 같은 r1의 닫힌 가지가 다음처럼 생성된다.

```lisp
(rule (run (qf u)) (run qa)
  (= (isB u) tt) (= (run qc) (run qc)))
```

그래서 실제 유한 타깃 peak는 다음과 같다.

```text
alpha-u:
run(qf(qd)) → run(qa)
run(qf(qd)) → run(qb)
```

두 후손은 기약이므로 이 타깃은 NO다. 충돌 입력 `alpha-identity0`에서는 두 번째 `run(qb)` 가지 하나만 남는다. 남은 원본 작동 관계는 `f(t:B)→b` 하나이며, B 항을 만드는 재귀 연산자가 없으므로 중첩 f의 서로 다른 깊이에서 동시에 활성화되는 원본 redex도 없다. 정적/step 보조 redex는 순수 불변 코드를 인자로 가진 경우에만 tt로 가며, 다른 혼합 항의 축약은 비활성 문맥 아래에서 독립이다. 따라서 이 작은 타깃의 **전체 합류 기대값은 YES**다. 외부 YES는 아직 확보하지 않았으며, 최소 확정 사실은 위의 관계 손실과 알파 비불변성이다.

### 보존 파일과 재현 범위

- `alpha-identity0.{source.json,ari,cops}`: 원본 NO, 타깃 관계 손실; 전체 타깃 기대 YES.
- `alpha-u.{source.json,ari,cops}`: 오직 원본 변수 이름 하나만 변경. 원본 NO, 타깃 NO의 위 유한 peak.
- `.ari`는 기존 `unfold.unfold(case)`의 실제 반환값 그대로다.
- `.cops`는 기존 `2026-11-29-confident-ownweb-join/probe.py`의 `convert` 반환값 그대로다.
- import 시 `-B`를 사용했고 기존 생성기의 `generate`/`submit`은 호출하지 않았다.

이 공격은 **현 연구용 전개 생성기의 신선성/문자열 처리 결함**이다. 본래 frozen 설계에서 모든 생성 변수에 진짜 fresh ID를 부여하고 필요한 가드를 구조적으로 붙인다는 전제가 있으면 이 공격은 막힌다. 이 보고는 제품 수정 지시나 제품 구현이 아니다. `qOPEN<sort>` 문자열을 `var<sort>`로 바꾸는 별도 후처리와 `freshN` 이름도 같은 이름 충돌 전제가 필요하지만, 그 두 지점은 여기서 별도 실행 반례로 세지 않았다.

## 2. split witness: 기존 반례를 재검토한 결과

```text
A < Val; a,b:Val; c:A
 a→b; a→c; b→c if b↓x:A
```

원본 A 항은 c 또는 열린 A 변수다. b는 유한 최소 유도에서 기약이다. b가 c/열린 A 변수와 JOIN한다는 증인이 없으므로 a의 b/c peak는 닫히지 않는다(NO).

mutable 원본 항에 전역 가드를 붙인 방법은 `x=a`로 `isA(a)→isA(c)→tt`와 `b↓a`(공통 후손 b)를 따로 만족시켜 b→c를 발화시킨다. 이 공격은 알려진 성공 공격이며 새 발견으로 세지 않는다.

완전 frozen에서는 `isA(qa)`가 기약이라 x=qa를 거부한다. x=qc에서는 `run(qb)↓run(qc)`가 먼저 필요하지만 qc로 가는 같은 조건 규칙밖에 없다. 조건 유도 높이의 엄격한 감소를 요구하면 최초 발화가 없다. varA(n) 가지도 run(qb)와 합쳐지지 않는다. 따라서 이 공격으로는 새 공통 후손을 만들지 못했다.

핵심은 같은 변수의 공유만으로는 split 증인을 막지 못하고, **정적 검사를 불변 구문에서 수행한다는 전제**가 필요하다는 점이다.

## 3. 상호 조건 순환: 새 작은 제출 가능 쌍

### 원본과 정확한 frozen 타깃

단일 sort V; `start,a,b,c,d:V`; 연산자는 모두 nullary.

```text
start→a
start→b
a→b if c↓d
c→d if a↓b
```

타깃에는 코드 상수 `qstart,qa,qb,qc,qd`와 `run/1`만 남겼다. 조건/규칙/변수의 의미 변화는 없다. 정확한 4규칙은 `mutual-cycle-negative.ari/.cops`에 있다.

```lisp
(rule (run qstart) (run qa))
(rule (run qstart) (run qb))
(rule (run qa) (run qb) (= (run qc) (run qd)))
(rule (run qc) (run qd) (= (run qa) (run qb)))
```

음성 원본과 타깃 모두 NO다. a→b를 처음 유한 유도하려면 더 낮은 높이의 c↓d가 필요하고, 이는 다시 더 낮은 a↓b를 요구한다. a≠b, c≠d이고 시작 단계가 없으므로 두 조건은 영원히 불가능하다. 따라서 `start→a,b`의 두 후손은 기약이다. 이는 자기 순환 하나만 탐지하고 상호 순환은 coinductive하게 승인하는 논증을 공격한다.

양성은 **무조건 c→d 한 규칙만** 더했다. `mutual-cycle-positive.ari/.cops`는 타깃에 `(rule (run qc) (run qd))` 하나만 추가했다. 이제 c↓d는 유도 높이 1이고, a→b가 유한하게 발화한다. start의 두 가지는 b에 합류한다. 모든 nullary 작동 규칙은 종료하고 유일한 peak가 닫혀 원본과 타깃 기대 YES다. 임의 타깃 문맥에서는 이 ground redex들이 같거나 disjoint이며 서로의 내부를 만들지 않는다. 이 쌍에는 추가 변수가 없어 보조 규칙 제거로 새 항이 조건에 유입되는 문제가 없다.

## 4. 보조 기호 대입과 arbitrary mixed terms

### 원본과 기존 정확한 규칙

```text
A,B < Val incomparable; c:A; d:B; p:B→B
p(z:B)→z
```

실제 `p-open-positive-specialized.ari`의 핵심은 다음이다.

```lisp
(rule (isB qd) tt)
(rule (isB (varB x)) tt (= (idok x) tt))
(rule (isB (qp u0)) tt (= (isB u0) tt))
(rule (step (qp z) z) tt (= (isB z) tt))
(rule (run (qp z)) (run z) (= (isB z) tt))
```

`z=tt`, `z=isB(qd)`, `z=run(qd)`, `z=varB(tt)`를 넣어 보았다. 첫/셋째는 isB 머리 규칙에 맞지 않는다. 둘째는 내부 `isB(qd)→tt` 후 isB(tt)에 막힌다. 넷째는 idok(tt)가 기약이다. 반면 qd와 varB(iz)는 허용된다. source variable code의 다른 ID로 RHS를 바꾸는 것도 `(step (qp z) z)`의 동일 변수 때문에 불가능하다.

실제 유한 혼합 항 경로:

```text
run(qp(isB(qd))) → run(qp(tt))
step(qp(isB(qd)),isB(qd))
  → step(qp(tt),isB(qd)) → step(qp(tt),tt)
```

모두 타깃의 정상 문맥 축약이다. `run(qp(tt))`와 마지막 step 항은 거기서 막힌다. 이들은 원본 코드로 복호화되지 않는다. 따라서 다음 두 강한 문장은 구별해야 한다.

- `Q(t)`가 **순수 코드이면** 그 내부에 타깃 redex가 없다: 이 예에서 참.
- qf/varS가 머리에 있는 모든 항의 내부에 redex가 없다: 위 혼합 항으로 거짓.

전체 타깃 합류를 증명하려면 비순수 항의 임의 문맥을 별도로 다뤄야 한다. 가능한 방향은 성공한 술어/step은 순수 코드만 받아들이고, 비순수 조각이 축약해서 순수 코드로 돌아올 수 없으므로 활성 성분들이 독립이라는 **추가 보조정리**다. 나는 이 보조정리의 일반 완결 증명을 인증하지 않았다.

## 5. 반복 변수: 같은 치환과 서로 다른 후손의 구별

blocked 대조는 공통 계약대로 `d,e:A`가 서로 다른 기약 상수이며
`pair(d,e)↓pair(x:A,x)`다. A에 d,e와 열린 변수만 있으면 불가능하다. frozen은 같은 코드 x를 두 번 쓰므로 이 공격을 막는다. x를 서로 다른 변수로 분할하면 x1=d,x2=e가 가능해져 잘못 발화한다.

추가 경계는 **반복 변수가 서로 다른 후손으로 갈 수 있는 정상 JOIN**이다.

```text
A<Val; a:A; d,e:Val; pair:Val Val→Val; start,bad,good:Val
a→d; a→e
start→bad
start→good if pair(d,e)↓pair(x:A,x)
```

정확한 정상 증인은 한 번의 치환 x=a다.

```text
pair(a,a) → pair(d,a) → pair(d,e)
```

따라서 조건은 참이다. d와 e는 서로 JOIN하지 못해도 상관없다. 두 복사본의 축약 경로까지 같게 강제하는 인코딩은 이 정상 조건을 지운다. 완전 frozen은 `run(qpair(qa,qa))→run(qpair(qd,qa))→run(qpair(qd,qe))` 문맥 경로를 허용하므로 이 공격에도 실패하지 않았다.

원본은 이미 a의 d/e peak로 비합류이므로, 전체 도구 NO만 얻어 이 조건의 성립을 검증했다고 주장해서는 안 된다. 이 항목은 **명시한 조건의 유한 증인**이다.

## 6. 추가 변수: sort 상실 후에도 원래 치환을 공유

```text
A<Val; a:A; b,start:Val; h:A→Val; ok:Val
a→b
h(a)→ok
start→x if b↓x:A ∧ h(x)↓ok
```

x=a의 정적 sort는 A다. 첫 JOIN은 `b ← a`, 두 번째는 `h(a)→ok`다. 같은 x=a를 끝까지 공유하므로 start→a는 정상 단계다. JOIN의 공통 후손 b를 x의 새로운 치환으로 덮어쓰면 h(b)로 바뀌어 잘못 거부한다. 이는 oriented 조건으로 바꾸거나 binder를 정규형으로 재바인딩하는 최적화에 대한 공격이다.

완전 frozen의 정확한 조건은 `isA(qa)↓tt ∧ run(qb)↓run(qa) ∧ run(qh(qa))↓run(qok)`이며 각각 유한 증인이 있다. RHS도 run(qa)다. 따라서 complete frozen에서의 새 실패는 찾지 못했다. 이 원본 전체에는 `h(a)→h(b),ok`의 독립 peak가 있으므로 전체 양성 대조라고 주장하지 않는다.

## 7. LHS sort 가드 생략은 원본 비합류를 실제로 숨긴다

```text
A,B<Val incomparable; c:A; d:B; g:Val; p:B→B
g→p(c)
g→c
p(z:B)→z
```

원본은 kind-only RHS p(c)를 허용하는 공통 계약의 범위다. p(c)는 kind 적합하지만 z:B에 c:A를 대입할 수 없어 기약이다. c도 기약이므로 g의 peak는 NO다.

타깃을 정렬을 지운 raw TRS `g→p(c); g→c; p(z)→z`로 옮기거나 frozen run/step의 isB(z) 가드를 생략하면 p(c)→c가 생겨 peak가 닫힌다. 그 raw TRS는 종료하고 p 규칙의 문맥 peak도 서로 합류해 YES다. 이것은 실제 새 JOIN이 원본 비합류를 가리는 최소 형식의 공격이다.

완전 frozen에서는 `isB(qc)`가 기약이라 run(qp(qc))를 줄이지 못한다. 기존 정상 p 양성이 MAYBE였다는 이유로 이 가드를 제거하는 것은 허용되지 않는다.

## 남은 의무와 보존

완전 frozen의 일반 결론에는 최소한 (a) 성공 정적 술어의 순수 문법 동치 (b) 유한 조건 유도 높이와 문맥 깊이에 대한 상호 귀납 (c) 순수 run의 모든 후손과 공통 후손 복호화 (d) 모든 열린 원본 변수의 서로 다른 typed ID 주입 (e) 전체 타깃의 arbitrary mixed 영역 합류 (f) 실제 생성기의 fresh 이름/기호 및 구조적 가드 부착이 필요하다.

이번 공격은 (f)의 실제 결함 하나를 구체적으로 확인했다. (a)–(e)의 반례를 찾지 못했다는 사실을 증명 인증으로 사용하지 않는다. 타깃의 전체 YES→원본 YES 주장과, 원본/타깃 관계 동치, 제한 사례 증거, fragment 속성 probe는 구별한다.

새 파일은 I 하위 경로에만 추가했다. 기존 파일·제품 코드·기본 체크아웃·AProVE·TSV·git을 변경하지 않았다. 커밋/새 worktree/외부 제출/대형 실행은 하지 않았다. 뒤이은 F/A/B 검토 내용은 이 독립 보고서에 섞지 않는다.
