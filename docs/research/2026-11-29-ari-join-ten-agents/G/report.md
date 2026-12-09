# G 독립 연구 — 계산·정적 검사 분해와 합류성 조합

작성 시각: 2026-11-29T15:58:32.789316+09:00 KST. 지정 HEAD `2b913d6c032afd066f09c42a76ef9a21396b4b58` 확인.
지정 공통 문서만 읽고 작성했다. 이 파일 저장 전 D 및 다른 신규 agent 보고는 읽지 않았다.
웹 제출·새 checker·시뮬레이터·AProVE·제품 변경·git 변경은 하지 않았다.

## 결론과 지위

**파일 C 자체의 CR + 파일 S 자체의 CR로 C∪S의 CR을 결론내릴 수 없다.**
조건의 JOIN을 각 파일 자체 관계로 해석하면 S를 추가하는 순간 C의 유한 조건 유도가 바뀐다.
아래 음성은 정적 검사 S가 계산 C를 전혀 호출하지 않고 정의 머리가 분리돼 있어도 이 실패를 보인다.

제한적으로 가능한 조합은 **정적 성공 의미를 먼저 반영한 유효 계산 C★**, 정적 검사 S,
그리고 두 **같은 의미 관계의 commute 증명**이다. 이 보고는 유한 환경 토큰 예에서 이를 정확히
구성한다. 일반 frozen 환경과 재귀 sort 문제를 해결했다는 주장은 하지 않는다.
실제 증인은 아래 유한 축약이다. 외부 도구 판정은 아직 없으며 `NOT-RUN`이다.

## 정확한 원본과 타깃

원본 선언은 한 kind의 `A < Val`, `b,start,ok:Val`, `c,d:A`, `h:A→Val`이다.
과적재·AC·owise는 없다. kind 항과 열린 항을 모두 포함하고 모든 문맥에서 축약한다.
원본 양성 규칙:

```text
b → d
c → d
h(c) → ok
h(d) → ok
start → x:A if b ↓ x ∧ h(x) ↓ ok
```

음성은 `bad:Val`과 `start→bad` 한 규칙만 추가한다. 정적 A 항은 정확히 c,d,열린 A 변수다.
b의 후손은 b,d이고 열린 A 변수는 기약이므로 열린 변수 가지는 불가능하다.
이 사례에서만 x=c,d로 제한할 수 있다. x=c는 b→d←c로 일반 JOIN을 성립시키며 b→*c는 없다.
후속 `h(x)↓ok`와 RHS도 같은 x를 쓴다. `source.json`이 정확한 선언과 범위를 보존한다.

타깃은 원본 기호를 직접 유지하므로 원본 kind 항 h(b), h(start) 및 열린 h(Z:A)의 문맥을
그대로 보존한다. 추가한 불변 환경 토큰 ec,ed는 각각 원본 c,d를 가리킨다.
일반 frozen 원본 코드가 아니라 이 유한 서명에 대한 토큰이다.

정적 S는 두 규칙이다.

```text
valid(ec) → tt
valid(ed) → tt
```

계산 C는 다음 일곱 규칙이다. 원본 조건을 matching/oriented로 바꾸지 않았다.

```text
b → d
c → d
h(c) → ok
h(d) → ok
proj(ec) → c
proj(ed) → d
start → proj(e) if valid(e) ↓ tt ∧ b ↓ proj(e) ∧ h(proj(e)) ↓ ok
```

음성은 C에 `start→bad` 하나를 추가한다.
`finite-env-{positive,negative}.{ari,cops}`가 정확한 전체 9/10규칙이다.

**임의 타깃 항 공격:** 어떤 규칙도 ec,ed를 RHS로 만들지 않는다.
따라서 임의 보조 항, 열린 타깃 변수, tt, valid(ec), proj(ec), h(ec), 다른 환경 토큰을
대입해도 `valid(e)↓tt`가 성립하려면 e는 처음부터 ec 또는 ed여야 한다.
valid의 성공 RHS는 tt뿐이고 tt는 기약이므로 별도 JOIN으로 순수성 검사를 우회하지 못한다.
이 사실은 불변 코드라서 자동으로 성립하는 일반 정리가 아니라 위 정확한 규칙 집합의 성질이다.

## 실제 JOIN·축약 증인과 예상 판정

양성에서 e=ec의 조건은 다음 유한 증인을 갖는다.

```text
valid(ec) → tt
b → d ← c ← proj(ec)
h(proj(ec)) → h(c) → ok
```

e=ed는 `proj(ed)→d`, `b→d`, `h(proj(ed))→h(d)→ok`다.
조건 유도가 start 자체에 의존하지 않아 순환 가정을 쓰지 않는다.
두 start 분기는 실제로 합쳐진다.

```text
start → proj(ec) → c → d
start → proj(ed) → d
```

음성의 `start→bad`와 위 d는 서로 다른 기약 후손이므로 원본/타깃 모두 NO다.
원본 양성도 start→c,d만 가능하고 h(c)의 안쪽/바깥쪽 peak는
`h(c)→ok`, `h(c)→h(d)→ok`로 닫혀 YES다. source h(b)→h(d)→ok도 보존된다.
타깃은 proj(ec),proj(ed)의 중간 상태를 더하지만 같은 peak만 가진다.

양성 전체 타깃의 무한 축약은 없다. 항 가중치를 합으로 정의하고 기호 가중치를
`start=10, proj=3, b=c=2`, 나머지=1, 변수=1로 두면 모든 실제 발화 규칙이 엄격히 감소한다.
위 guard exactness로 조건부 RHS가 proj(ec),proj(ed)뿐임을 먼저 사용한다.
국소 peak는 start의 두 분기와 h(c)의 안쪽 c→d 겹침, 그리고 독립 위치뿐이다.
앞의 증인이 모두 닫고 독립 위치는 교환한다. 이 유한 관계의 종료+국소 합류로 전체 열린
타깃 항까지 양성 YES를 논증한다. 이것은 새 checker의 탐색 결과가 아니다.

| 파일 | 수학적 예상 | 외부 결과 | 역할 |
|---|---|---|---|
| finite-env-positive | YES | NOT-RUN | 전체 타깃 |
| finite-env-negative | NO | NOT-RUN | 위 한 규칙 추가 |
| compute-alone-negative | YES | NOT-RUN | 잘못된 모듈별 추론 대조 |
| static-alone | YES | NOT-RUN | S 자체 |
| effective-compute-positive | YES | NOT-RUN | 정적 의미 반영 C★ |
| effective-compute-negative | NO | NOT-RUN | 정적 의미 반영 C★ |

## 단순 모듈 조합이 실패하는 정확한 이유

`compute-alone-negative`는 위 C 음성을 **S 없이** 그대로 검사하는 입력이다.
valid(t)는 C 안에서 tt로 갈 수 없으므로 조건부 start 규칙은 어떤 유한 유도로도 발화하지 않는다.
실제 C 관계는 b→d,c→d,h(c/d)→ok,proj(ec/ed)→c/d,start→bad뿐이며 CR이다.
S는 겹침 없는 두 ground 규칙으로 CR이다. 그런데 C∪S는 start→bad,d로 NO다.

따라서 root 머리 분리, S의 종료·CR, S가 C를 호출하지 않는 단방향 의존성까지 갖춰도
**C 단독 판정은 합집합에서 C 규칙이 유도하는 관계의 판정이 아니다.**
비교해야 할 관계를 고정하지 않고 commute를 검사해도 의미가 없다.

조건을 모두 고정한 뒤에도 비변수 중첩을 검사해야 한다. 별도 최소 무조건 반례:

```text
C: a → b
S: test(a) → tt; test(b) → ff
```

C,S 각각 CR이나 test(a)→tt 및 test(a)→test(b)→ff로 합집합 NO다.
S가 계산 가능한 원본 자료를 읽는 순간 test(a)의 루트와 a의 안쪽 단계가 겹친다.
불변 토큰에서 검사하는 위 제안은 정확히 이 겹침을 제거한다.

## 이 사례에서 안전한 분해 C★ + S

S 성공의 정확한 유한 cover를 먼저 증명하여 C의 start 규칙을 다음 둘로 바꾼다.
다른 여섯 계산 규칙은 동일하다. `effective-compute-*.ari`가 전체 C★다.

```text
start → proj(ec) if b ↓ proj(ec) ∧ h(proj(ec)) ↓ ok
start → proj(ed) if b ↓ proj(ed) ∧ h(proj(ed)) ↓ ok
```

추가 변수 e는 사라지지만 각 남은 조건은 여전히 일반 JOIN이다.
양성/음성에서 C★∪S와 C∪S의 실제 한 단계 관계가 같다.
C★ 조건은 S 기호를 포함하지 않으며 C★의 ground LHS/RHS/조건에서 S-redex가 생기지 않는다.
S-redex valid(ec/ed)에는 C★-redex가 없다. 따라서 혼합 peak는 독립 위치에서만 생기고
한 단계씩 정확한 사각형으로 교환한다. 임의 혼합 항·열린 항의 문맥에도 이 논증이 적용된다.
이때 C★의 CR과 S의 CR을 조합할 수 있다. 음성 C★는 이미 NO이므로 잘못된 YES가 나오지 않는다.

일반 관계 정리의 정확한 사용은 다음과 같다. 같은 집합 D 위에, **전체 유한 조건 의미를 이미
고정한** 관계 →C,→S가 있고 D가 두 관계에 닫혀 있다고 하자.
각 관계가 CR이고 모든 혼합 다단계 peak `u ←C* t →S* v`에 대해
`u →S* w ←C* v`가 존재하면 합집합은 CR이다.
이 Hindley–Rosen 조합은 정적 분석 파일의 문법적 분리만을 전제로 하지 않는다.
정리와 commute 정의는 [Nagele, Mechanizing Confluence, §2.2, Lemma 2.19](https://jnagele.net/publications/Nagele-thesis.pdf)에서 확인했다.

타깃 전체 CR 대신 순수 도달 영역 D에만 적용해도 원본 CR로 옮길 수 있지만, 이는 별도 정리다.
완전한 모의와 순수 후손 불변식, 공통 후손 복호화가 필요하며 전체 checker YES와 섞지 않는다.

## 새 JOIN 복호화와 제한

원본 기호만으로 된 타깃 항에서 출발한 후손은 원본 기호·같은 열린 변수 및
proj(ec),proj(ed)만 더 포함한다. 조건 안의 valid는 RHS에 삽입되지 않는다.
π(proj(ec))=c, π(proj(ed))=d, 나머지는 원본 기호·변수 identity의 동형 확장으로 둔다.
도달 영역에서 모든 타깃 한 단계는 π 아래 원본 한 단계 또는 stutter다.
특히 start→proj(ec)는 원본 start→c로, proj(ec)→c는 stutter로 간다.
따라서 순수 원본 양쪽의 타깃 공통 후손 J는 π(J)라는 원본 공통 후손을 갖는다.
보조 중간항을 이용해 원본 비합류를 숨기지 않는다.

이 독립 후보는 기존 finite-binder와 원본이 겹친다. 차이는 정적 검사와 계산을 실제로 분리하고,
같은 유한 불변 환경을 여러 JOIN/RHS에 재사용하며, 파일별 CR 합성이 왜 틀리는지 대조를 추가한 점이다.
일반 frozen 후보의 대안 완성이 아니다. p:B→B처럼 B 항이 무한하거나 환경 투영 자체가
임의 q 코드를 반환하면 유한 cover·임의 보조 대입 차단·projection/조건의 교환을 다시 증명해야 한다.
반복 변수, 빈 sort의 열린 분기, 다중 kind·과적재는 이 유한 예에서 자동 해결됐다고 주장하지 않는다.

지원 경계에서 열려 있는 주요 의무는 다음과 같다.

1. S를 지운 C 파일이 아니라, S 성공을 반영한 유효 C 관계를 어떻게 유한 ARI로 표현할지.
2. 불변 환경의 여러 projection이 조건·RHS에서 한 원본 치환으로 복호화되는지.
3. 모든 타깃 후손과 새 JOIN이 원본 관계로 투영되는지. 모의만으로 부족하다.
4. 공유 생성자/비선형/보조 기호의 혼합 peak와 조건 활성화가 commute를 깨지 않는지.

모든 입력은 합성 예이며 주 세션만 외부 웹 실행할 수 있다.
문법 감사와 해시는 validation.json에, 원본과 범위는 source.json에 기록한다.


## 독립 저장 후 교차 검토에서 확인한 중복

2026-11-29T16:01:45.063745+09:00 KST. 독립 본문의 SHA-256은 validation.json의
`independent_report_sha256_before_D`에 보존했다. D/report.md를 읽은 뒤,
G의 finite-env 양음성이 D env-binder 양음성과 `accept/valid`, `value/proj`,
`envc/ec`, `envd/ed`, `rho/e`의 기호 치환 및 규칙 순서만 다른 동일 계열임을 확인했다.
별개 신규 번역 성공이나 별개 외부 실행으로 세지 않는다. G 입력 자체는 NOT-RUN이며
D 동일 계열의 실제 웹 결과는 주 세션의 D 실행 기록을 따른다.
G의 추가 내용은 C 단독/S 단독의 자체 JOIN 의미와 합집합의 유도관계를 구별하는
모듈 조합 반례 및 정적 의미 반영 C★의 commute 전제다. 교차 검토는 review-D.md에 있다.
