# 바인더·kind를 기존 JOIN 검사기에 전달하는 번역 실험

2026-11-28–29 KST. **완료 기준을 통과한 성공 후보는 없다.**
제품 코드는 변경하지 않았다. 이 디렉터리는 연구용 합성 입력과 증거다.

- 작업트리: `/root/.codex/worktrees/fcd5/spectec-core`
- 브랜치: `feat/rewrite-sorted-confluence`
- HEAD: `2b913d6c032afd066f09c42a76ef9a21396b4b58`
- 기존 계획의 일반 membership 가드안은 반례로 기각된 상태를 유지한다.
- 이전 정적 탐색기·Python 증거 검증기를 합류성 검사기로 사용하지 않았다.
- MFE ERROR 차단과 `UNVERIFIED-TOOL` 정책을 변경하지 않았다.

## 실제 검사 결과

ARIWeb의 현재 폼을 `ariweb-form.html`에 저장하고
`CR/2025/CTRS/CO3`, `CR/2025/CTRS/CONFident`를 사용했다.
모든 제출은 작은 합성 ARI JOIN 입력이며 예산은 각각 **5초**, 실행은 직렬이다.
외부 실행 범위는 2026-11-28 23:54:28–2026-11-29 00:01:45 KST다.

25개 번역 입력 × 2개 도구 = 50회:

| 결과 | 횟수 | 해석 |
|---|---:|---|
| YES | 0 | 성공 후보 없음 |
| NO | 2 | 반복 변수 음성의 두 구성에서 CO3가 원래 a 분기를 검출 |
| MAYBE | 23 | CO3 미증명 |
| Unknown | 25 | CONFident 서비스 판정. HTML에는 `(Timeout)`, 표시시간 6.00s |

별도 서비스 대조 4회는 양성 입력 CO3/CONFident **YES/YES**, 음성 입력
**MAYBE/NO**였다. 이들은 번역 성공 수에 포함하지 않는다.
기존 기록을 복사해 결과로 삼은 것이 아니라 동일 예산으로 새로 실행했다.

CO3는 번역 25개 모두 `Succeeded in reading`과 `(CONDITIONTYPE JOIN)`을
출력했다. CONFident의 번역 응답은 원시 도구 출력이 비어 있어 **입력 수용까지
확인했다고 주장하지 않는다**. HTTP 성공과 Unknown만 확인했다.
바이너리 버전·해시·독립 증명 인증은 확보하지 않았다.

| 실제 번역 입력 계열 | 관계형 run | 규칙별 run | 좁은 바인더 머리 전개 |
|---|---|---|---|
| 기존 split 반례 / b→c 추가 양성 | M/U, M/U | M/U, M/U | M/U, M/U |
| 수정한 binder 양성 / bad 분기 음성 | M/U, M/U | M/U, M/U | M/U, M/U |
| p의 좁은 매칭·열린 변수 양성 | 입력 작성, 외부 미실행 | M/U | 해당 변환 적용 대상 아님 |
| 반복 변수 음성 | 입력 작성, 외부 미실행 | NO/U | NO/U |
| cat/cons kind 음성¹ | 입력 작성, 외부 미실행 | M/U | 해당 변환 적용 대상 아님 |
| 바깥/안쪽 분기 음성 / 연결 추가 양성 | 입력 작성, 외부 미실행 | M/U, M/U | 해당 변환 적용 대상 아님 |
| 빈 sort 열린 항 음성 | 입력 작성, 외부 미실행 | M/U | 해당 변환 적용 대상 아님 |

M=MAYBE, U=Unknown. 각 칸은 CO3/CONFident.
최초 binder 두 입력도 세 구성에서 M/U였으나 양성 설계가 잘못되어 대조
통과 판단에서 제외했다. 아래 정정 절에 설명한다.

## 1. 불변 코드 + 관계형 step

원본 연산자 f는 **축약 규칙이 없는** `qf`로, 정렬 변수 `Z:S`는
`varS(iz)`, 다른 변수는 `varS(isu(iz))` 등 서로 다른 불변 코드로 옮긴다.
`idok`는 유한 자연수 코드만 승인한다. 원본 변수마다 하나의 코드를 공유한다.
원본의 선언·subsort는 `isS` 규칙으로, kind 적합성은 별도 `kind` 규칙으로 옮긴다.
원본 기호를 직접 축약하는 기존 membership 안과는 달리 `isS`의 **순수 코드**
인자 내부에서는 원본 축약이 일어나지 않는다.

원본 규칙과 JOIN은 다음 실제 ARI 패턴을 사용한다.

```text
l → r if s ↓ t; 변수 x:S

(rule (step Q(l) Q(r)) tt
      (= (isS x) tt)
      (= (run Q(s)) (run Q(t))))
(rule (run x) (run y) (= (step x y) tt))
```

`Q(...)`는 설명용 표기이며 실제 `.ari`에는 모두 구체적인 `qf` 기호가 있다.
조건을 matching/oriented로 바꾸지 않는다. CO3 출력의 내부 oriented 변환은
도구 자신이 수행한 것이고 제출 형식은 `(format CTRS join)`이다.

각 연산자의 **모든 인자 위치**에 step의 문맥 규칙을 추가한다. 이항 f의 첫 위치:

```lisp
(rule (step (qf x z) (qf y z)) tt
      (= (step x y) tt) (= (kind z) tt))
```

문맥에는 sort 가드를 붙이지 않는다. kind-only 중간항을 허용하기 위해서다.
단, 원본 규칙의 변수에는 원래 sort 가드를 유지한다. 현재 연구 emitter는
단일 연결 kind·비과적재 서명의 작은 fixture만 다룬다.

기존 반례의 실제 핵심 규칙은 다음과 같다.

```lisp
(rule (isA qc) tt)
(rule (step qa qb) tt)
(rule (step qa qc) tt)
(rule (step qb qc) tt (= (isA x) tt) (= (run qb) (run x)))
(rule (run x) (run y) (= (step x y) tt))
```

`x=qa`이면 `isA(qa)`는 기약이므로 이전의 분기 증인 공격은 막힌다.
`x=qc`는 타입 검사를 통과하지만 `run(qb)↓run(qc)`를 먼저 증명할 수 없어
최소 유도 의미에서는 b→c가 생기지 않는다. 정렬 변수 코드도 qb와 JOIN하지 않는다.
이는 **작은 입력의 유도 검토**이며 외부 NO 판정을 확보한 것은 아니다.

실측: split 양성·음성 및 수정 binder 양성·음성 모두 CO3 MAYBE,
CONFident Unknown. 따라서 실용 성공 후보로 채택하지 않는다.

## 2. run 규칙 전개

일반 `run(x)→run(y)` 대신 원본 규칙마다 직접 run 규칙을 만들고,
각 문맥 위치에도 run 규칙을 만든다. step과 정적 코드 체계는 같다.

```lisp
(rule (run qa) (run qb))
(rule (run qa) (run qc))
(rule (run qb) (run qc) (= (isA x) tt) (= (run qb) (run x)))
(rule (run (qf x z)) (run (qf y z))
      (= (step x y) tt) (= (kind z) tt))
```

이 구성은 일반 출력 변수 y를 모든 run 규칙에 두는 것을 피하지만,
문맥 규칙에는 아직 조건에서 정해지는 y가 남는다. 이 점이 도구 실패의
원인이라고 실측으로 격리한 것은 아니다.

실측: 양성 YES 없음. 반복 변수 음성에서 CO3 NO 하나만 얻었다.
그 증인은 `run(qa)→run(qb),run(qc)`의 기존 비합류다. 따라서 이 NO만으로
반복 변수 조건의 정확성까지 검증됐다고 주장하지 않는다.

## 3. 좁은 추가 변수의 정적 머리 패턴 전개

2번에서 좁은 추가 변수의 `isA(x)`를 전체 선언이 허용하는 머리 패턴으로
한 번 전개한다. 주 반례의 A 코드는 정확히 qc 또는 `varA(i)`이므로:

```lisp
(rule (run qb) (run qc) (= (run qb) (run qc)))
(rule (run qb) (run qc)
      (= (run qb) (run (varA i))) (= (idok i) tt))
```

치환은 LHS·RHS·모든 조건에 **동시에** 적용한다. 반복 x를 서로 다른 변수로
나누지 않는다. 재귀 sort 전체를 유한 값 목록으로 근사하지 않고 선언 한 층만
전개하며, 인자의 sort 제약은 남긴다. 열린 원본 항을 제외하지 않기 위해
`varA(i)` 가지도 남긴다.

실측: split과 수정 binder 양성·음성 모두 M/U. 반복 변수 음성은 NO/U.
좁은 바인더를 노출해도 성공 대조를 통과하지 못했다.

## 요구 경계 사례 검토

완전한 타깃 JOIN 실행은 위 기존 검사기에 맡겼으며 미증명 결과는 그대로 둔다.
아래 Maude 실측은 명시한 부분만 실행한다. 새 Python 합류성 검사기는 없다.

| 경계 | 구체적인 확인 | 증거의 한계 |
|---|---|---|
| 기존 분기 증인 | `isA(qa)` 기약, qc는 tt. 순수 코드 qa 자체에는 a→b/c가 없음 | 전체 번역의 NO 미확보 |
| 정상 좁은 바인더·후속 JOIN·RHS | 수정 fixture: b:Val, c,d:A, b→d, c→d, h(c)→ok, h(d)→ok, start→x if b↓x:A ∧ h(x)↓ok. x=c/d 모두 허용되고 결과는 d로 JOIN. b→*c는 불가능 | 실제 `.ari`는 같은 x를 공유하지만 checker M/U |
| 반복 변수 | `qpair(x,x)`를 유지. 코드 qa는 A가 아니어서 기존 x=a 공격 차단. 전개형도 qc/qc 또는 같은 varA(i)/varA(i) | CO3 NO는 기존 a peak의 증인; 조건 전체의 정확성은 별도 |
| p의 잘못된 대입 | 생성된 `step(qp(z),z)→tt if isB(z)↓tt`에서 qc:A 거부, qd:B 승인 | 무조건 원본에 대한 실제 step 부분을 Maude로 실행 |
| 비ground | `step(qp(varB(iz)),varB(iz))→tt`; varA(iz)는 거부. 다른 변수 ID로 바꾼 결과도 거부 | 임의 열린 항 전체의 일반 정리는 미완성 |
| 보조 기호 치환 | tt, isB(qd), run(qd)를 p의 B 인자로 넣은 step은 tt에 이르지 못함. `varA(tt)`도 거부 | 유한 음성 대조 + 아래 순수성 논증 의무 |
| kind 회복 | 원본/생성 step 모두 cons(a,cat(cons(b,nil),nil)) → cons(a,cons(b,cat(nil,nil))) → cons(a,cons(b,nil)) | 최종 List 회복은 static Maude 질의도 확인 |
| kind 실패 | cons(a,cat(a,nil))은 원본에서 0회 축약. 코드 kind는 참이나 List는 거부; cat(a,nil)→a step도 거부 | 이 항에서의 관찰 |
| 바깥/안쪽 분기 | `step(qf(qg(qa)),qp)`와 `step(qf(qg(qa)),qf(qb))` 모두 tt; 이어 qf(qb)→qq | 평가 순서를 강제하지 않음 |
| 빈 sort | 원본 S 생성자가 없어도 `varS(iz)`가 `f(Z:S)→a,b`의 정렬 변수를 표현 | 외부 checker M/U; ground-only로 결론 축소하지 않음 |

`static-only.maude`는 **정적 술어 부분만** 그대로 옮긴 20개 질의이며
20개 모두 예상 결과와 일치했다. `step-fragment.maude`는 무조건 원본을 가진
p/kind/branches의 **실제 생성 step + 정적 술어**만 실행한 17개 질의이며
17개 모두 일치했다. 이 부분은 모든 조건 변수가 LHS에 바인딩되고 원본 JOIN
조건이 없기 때문에 실행 가능하다. `run`을 이 Maude 부분 검사에 넣지 않았다.
이 수치들은 완전한 JOIN 타깃이나 합류성 검사의 성공 수가 아니다.

## 원본 대조에 대한 정정

### cat/cons는 전체 kind 영역에서 양성 대조가 아니다

초기 `kind-positive`라는 파일명/기대값은 잘못되었다. 입력·응답은 보존하고
`expectation-corrections.json`에 **NO**로 정정했다. 그 원본 선언은:

```text
List < Text < Val
cat : Text Text → Text
cons : Val List → List
nil : List; a,b : Text
cat(nil,ys:Text) → ys
cat(cons(x:Val,xs:List),ys:Text) → cons(x,cat(xs,ys))
```

실제 Maude `search … =>! N:[Val]`가 다음 두 기약항을 반환했다.

```text
t = cat(cons(cat(cons(a,nil),b),nil),nil)
t →* cat(cons(cons(a,b),nil),nil)
t →* cons(cons(a,b),nil)
```

즉 출발항의 두 후손이다. `cons(a,b)`는 b:Text가 List가 아니므로 kind-only다.
안쪽을 먼저 축약하면 원래 바깥 규칙의 x:Val 매칭이 막히고 cat이 남는다.
바깥을 먼저 축약하면 cat을 제거한 두 번째 후손으로 간다. 이 둘은 기약이다.
타깃 step 실측에서도 두 첫 단계를 모두 승인하고, sort를 잃은 뒤의 잘못된
바깥 step은 거부했다. **합성 사례의 발견이며 실제 P4 사양 결함이라는 주장은 아니다.**

### 최초 좁은 바인더 예도 전체 양성이 아니었다

`binder-positive`의 c:A→d:Val과 h(c)→ok는 `h(c)→h(d)`를 만들며,
h(d)와 ok는 서로 다른 기약항이다. start의 조건은 이 두 항을 줄이지 못한다.
이를 양성으로 세지 않았다.

새 `binder-control-positive`는 d:A로 선언하고 h(d)→ok를 추가하여 이
독립 peak를 닫았다. b/c의 JOIN은 d이며, start의 가능한 RHS c/d도 d로 합쳐진다.
`binder-control-negative`는 **여기에 start→bad 하나만** 추가한다.
새 양성/음성 쌍을 세 구성·두 도구에서 전체 재실행했으며 기존 결과와 섞지 않았다.

## 새 JOIN이 원본 비합류를 가릴 가능성

원본 단계 모의만으로 원본 YES를 승격하지 않는다. 필요한 핵심 의무는
**순수 코드에서 출발한 run의 모든 타깃 단계와 JOIN을 원본에 반영**하는 것이다.
검토 방향은 다음과 같지만 일반 건전성 정리가 완료됐다는 뜻은 아니다.

1. qf, varS, iz, isu 머리에는 규칙이 없다. 다른 보조 머리의 결과는 tt 또는
   run이므로 보조 항이 순수 원본 코드나 변수 ID로 변하지 못한다는 순수성 증명.
2. isS(code)↓tt가 코드가 나타내는 **원래 구문적 sort**와 동치임을 증명.
   선언·subsort는 전체 원본을 사용하며 kind-only 항에 sort를 부여하지 않는다.
3. 유한 조건 유도 높이와 step 문맥 깊이에 대한 상호 귀납으로
   step(Q(s),Q(t))↓tt iff s→t 및 run 경로의 반영을 증명.
   원본 조건의 두 경로가 동일한 후손을 쓰는 일반 JOIN을 그대로 유지해야 한다.
4. run(Q(s))에서 도달 가능한 모든 항이 run(Q(t)) 형태의 순수 코드이고,
   두 run 항의 공통 후손이 원본의 공통 후손을 주는지 증명.
5. 원본의 모든 유한 비ground 항을 서로 다른 자연수 ID의 정렬 변수 코드로
   주입한다. 이는 소스 열린 항을 타깃 ground 코드로 옮기는 것이며,
   원본 ground 합류성만 확인하고 끝내는 것이 아니다.
6. 모든 종류의 과적재·여러 kind·서명 누락·AC/owise 등의 범위는 별도 처리해야
   한다. 현재 emitter가 그 일반성을 구현했다고 주장하지 않는다.

보조 영역 전체의 타깃 합류성도 검사기는 요구한다. 위 반영 논증이 성립하더라도
검사기가 그 타깃을 증명할 수 있다는 보장은 없으며, 이번 실측은 그 간극을
해결하지 못했다. 일반 run을 전개하거나 좁은 타입 머리를 한 번 펼치는 것으로는
성공 대조를 얻지 못했다. 예산을 늘리거나 대형 입력을 제출하지 않았다.

## 파일·재현·보존

- `*.source.json`: 원본 서명·subsort·변수 sort·규칙·예상 성질.
- `*.ari`: 실제 제출 가능 입력. `experiment.py`, `unfold.py`: 연구용 생성기.
- `*.request.json`, `*.html`, `*.txt`, `*.result.json`: 각 실행의 정확한 요청,
  원시 응답·출력·도구 라벨·5초 예산·KST 시각·해시.
- `results.json`: 원시 HTML을 다시 읽은 집계. 처음 네 Unknown은 서비스의
  Timeout annotation 때문에 초기 parser가 UNPARSED로 남겼다. 원시 파일을
  덮어쓰지 않고 `validation.json`의 parse_corrections에 정정 근거를 남겼다.
- `source-boundaries.maude/.stdout/.stderr`: 원본 sort/kind·열린 항 실측.
- `static-only*`, `step-fragment*`: 실행 가능한 부분의 제한된 실측.
- `audit.py`: 입력/응답 해시·직렬 실행·정적 질의·기존 파일 보존 확인.
  **의미 탐색기나 합류성 검사기가 아니다.**

```sh
TZ=Asia/Seoul python3 -B docs/research/frozen-join-translation-experiments/audit.py
```

실험 재실행은 새 결과 이름/디렉터리를 사용해야 한다. runner는 이미 있는
결과를 덮어쓰지 않고 중단한다. 기존 TSV에는 어떤 결과도 합치지 않았다.

시작 당시 수정/미추적 파일 **97개 모두 해시 동일**을 확인했다.
이번 쓰기는 이 새 연구 디렉터리에 한정했다. 기본 체크아웃·제품 코드·기존
계획·기존 증거를 변경하지 않았고 커밋·push·merge·새 작업트리 생성은 없다.
다른 작업의 AProVE 프로세스는 확인만 했다. 실제 사양 외부 전송, 대형 스윕,
웹 CLI 통합, 로컬 배포 검색 재시작도 하지 않았다.

**검증된 성공 후보가 없으므로 제품 구현을 추천하거나 시작하지 않는다.**
