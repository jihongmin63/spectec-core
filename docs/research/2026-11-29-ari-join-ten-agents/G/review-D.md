# G → D 교차 검토

작성 시각: 2026-11-29T16:01:45.063745+09:00 KST. G/report.md를 먼저 저장하고 SHA-256을 validation.json에 남긴 뒤
D/report.md를 읽었다. 이 검토는 D의 신규 보고서 한 개만 대상으로 한다.

## 판단

**D의 6개 유한 환경 입력에는 아래 공격으로 드러난 결함이 없다. 일반 frozen 공유환경으로의
확대는 별도 의무로 남는다.** D는 이 경계를 정확히 표시하고 있다.
G의 `finite-env-{positive,negative}`는 D의 `env-binder-{positive,negative}`와
`accept↔valid`, `value↔proj`, `envc↔ec`, `envd↔ed`, `rho↔e` 기호 치환과 규칙 순서만 다른
같은 계열이다. 두 독립 사례를 서로 다른 신규 번역 성공으로 세거나 중복 웹 실행할 이유가 없다.
외부 결과는 주 세션의 D 실행 기록을 보며, G 입력 자체 상태는 여전히 NOT-RUN이다.

G의 독자적인 반례는 이 D binder 음성에서 **accept 두 규칙을 분리**하는 것이다.
계산 C 단독은 자체 JOIN 의미에서 accept가 절대로 tt와 JOIN하지 못해 조건부 start가 꺼지고 CR이다.
정적 S 단독도 CR이다. 합집합은 start→bad,d로 NO다. 이는 D finite 후보의 결함이 아니라
같은 후보에 `C YES + S YES ⇒ union YES`를 적용할 수 없다는 직접 증인이다.
D가 서술한 유효 ground TRS 전개는 정적 성공 의미를 이미 반영한 C★이므로 그 관계에 대해서는
혼합 peak와 commute를 별도로 증명하여 조합할 수 있다. 파일 자체 의미와 합집합에서 유도된
계산 관계를 반드시 구분해야 한다.

## 유한 토큰과 일반 frozen 환경의 다른 전제

| 논점 | 제출한 유한 D 사례 | 일반 frozen 공유환경 |
|---|---|---|
| 초기 선택 | 미리 검증된 σj 하나에 nullary envj | 재귀 코드 Xi와 typed variable ID |
| 열린 항 | 해당 JOIN에서 열린 A 가지가 불가능함을 사례별 증명 | 모든 열린 원본 항을 코드로 포함해야 함 |
| accept 역방향 | 성공이면 rho가 envj 상수임; 모든 실제 규칙이 ground | 임의 보조/혼합 항과 collapsing RHS까지 보아야 함 |
| 조회 | envj의 결정적 ground 값 σj(x) | 임의 크기 코드의 치환·투영·문맥 실행 |
| typing 장벽 | envj 자체가 불변; 조회된 c,d는 축약 가능 | q/var/ID 문법 전체의 순수성과 sort 일치 |
| 새 JOIN | value(envj)를 원래 σj(x)로 투영 가능 | run의 모든 후손과 공통 후손 복호화 필요 |

유한 사례에서 raw 데이터 c를 만들어내는 `value(envc)→c`는 올바르다.
검사 대상은 envc이고 원본 선택은 c이며, 이후 c→d는 원본이 허용한 평가다.
일반 frozen 코드 계열의 “보조 연산은 raw q 코드를 만들지 않는다”라는 충분조건을 이 사례에
소급해서 요구하면 안 된다. 반대로 이 작은 projection의 성공을 임의 코드 생성 연산의
건전성 증명으로 쓰면 안 된다.

## 공격 1 — 불변 토큰·결정적 조회만으로는 부족하다

D가 실제로 요구한 `value(envj)=σj(x)`의 정적 일치를 빼면, 토큰 불변성과 조회 결정성을
모두 유지해도 split 반례가 돌아온다. 정확한 원본은 공통 split 음성이다.

```text
A < Val; a,b:Val; c:A
 a→b
 a→c
 b→c if b↓x:A
```

원본 NO의 기약 후손은 b,c다. 다음 **잘못된 변형**은 D의 value 한 규칙에서 c를 a로 바꾼 것이다.

```text
accept(envc)→tt
value(envc)→a
 a→b
 a→c
 b→c if accept(rho)↓tt ∧ b↓value(rho)
```

rho=envc로 `accept(envc)→tt`, `value(envc)→a→b`이므로 두 조건이 더 작은 유도로 성립한다.
그 결과 b→c가 발화하고 a의 포크가 c에서 합쳐진다. 이 작은 타깃 전체도 CR이다.
실제 관계는 위 다섯 ground 규칙에서 조건부 b→c가 활성화된 관계이며,
a→b→c/a→c, value(envc)→a→*c의 모든 분기가 닫히고 감소한다.

이 변형은 보조 조회 자체는 결정적·종료·CR이고 envc 상수도 변하지 않는다.
그런데 accept 메타데이터는 A를 말하면서 조회값 a는 선언상 Val뿐이다.
따라서 “같은 환경 객체”와 “결정적 조회”의 조합에 **조회값의 원래 정적 치환 일치**가 추가로 필요하다.
D의 실제 입력은 value(envc)→c이므로 이 공격에 해당하지 않는다.

## 공격 2 — 일반 projection fallback이 RHS에서 보조 항을 유출한다

D binder 양성 전체에 `value(X)→X`라는 무조건 fallback 한 규칙만 더한다고 하자.
원본 규칙은 그대로다. rho=envc의 조건은 여전히 정상 경로로 성립한다.
그 후 RHS의 조회는 조건과 독립적으로 다음 분기를 허용한다.

```text
start→value(envc)→c→d
start→value(envc)→envc
```

d와 envc는 서로 다른 기약 항이다. 원본 양성은 CR이나 이 확장 타깃은 NO가 된다.
이것은 타깃 YES를 이용한 원본 오판의 증인은 아니지만, 순수 후손 불변식과 전체 타깃 합류성이
쉽게 깨짐을 보여준다. 조건에서 한 번 정상 조회했다고 해서 후속 JOIN 또는 RHS의 같은 조회
출현이 그 경로로만 축약되는 것은 아니다. 최소 유한 조건 유도도 이 문제를 막지 않는다.
D의 실제 projection에는 fallback이 없으며 ground 단일 조회만 있으므로 이 공격을 통과한다.

더 약한 경계 probe로, 유한 계에 untyped 직접 규칙 `p(X)→X`만 추가해도
`accept(p(envc))→accept(envc)→tt`가 된다. 그러면 “envc를 RHS에 문자 그대로 쓰는 규칙이 없다”는
단순 구문 검사만으로 `accept 성공 ⇒ 입력이 처음부터 envc`를 결론낼 수 없다.
변수 RHS가 임의 혼합 항 안의 토큰을 꺼낼 수 있기 때문이다. 이 probe만으로 전체 번역이
틀렸다고 판정하지는 않는다. 초기 토큰 invariant의 증명을 다시 해야 한다는 뜻이다.
원본 p(z:B)→z를 frozen의 `run(qp(X))→run(X)`로만 실현하고 raw code/token을 반환하지 않는
D 일반 후보는 이 직접 p fallback과 구별해야 한다.

## 공격 3 — 후속 JOIN과 RHS의 공통값을 캐시하면 일반 의미를 잃는다

D가 제시한 `a,d,e:A; a→d; a→e`에서 원래 σ(x)=a를 택하면
`pair(a,a)→*pair(d,e)`가 가능하다. 같은 원래 치환의 두 출현이 서로 다른 합법적 후손으로
가는 것은 일반 JOIN의 정상 의미다. 따라서 반복 x를 하나의 memoized 정규형으로 강제하면
과소 근사한다. D의 반복 변수 설명은 이 점을 정확히 지킨다.

검증할 불변식은 “조회 결과가 항상 같은 최종 후손”이 아니라
**각 조회 평가가 같은 원래 σ(x)에서 출발한 원본 경로로 복호화된다**는 것이다.
후속 `h(x)↓ok`와 RHS에 동일한 env 토큰이 보인다는 사실만으로 이 복호화가 성립하지 않는다.
공통 split의 mutable env 반례 및 공격 1,2가 각각 정적 일치/조회 보조규칙의 독립 의무를 보인다.

## frozen 후보에 필요한 남은 증명

D §4는 올바른 연구 스키마이며 완성된 번역 증명은 아니다. 다음을 명시해야 한다.

1. q 생성자, typed var 생성자, ID 생성자, 성공 표식 tt와 보조 기호의 namespace를 분리한다.
   특히 ID 문법은 varB(tt)를 거부하고 서로 다른 ID를 합치지 않아야 한다.
2. `isS(X)↓tt`의 유한 유도가 성공하면 X가 처음부터 순수한 정적 S 코드였음을 보인다.
   “q 머리를 RHS에 문자 그대로 쓰지 않는다”보다 모든 보조 치환·collapsing 경로를 포함하는
   의미적 data barrier가 필요하다. 동적으로 코드를 반환하는 projection을 넣으면 그 정리를 다시 증명한다.
3. run/step의 조건과 문맥 축약을 유한 유도 높이에 따라 상호 귀납한다. 문맥 규칙은 sort 없는
   kind 위치에서도 허용하고, 최초 typed 매칭과 kind 실행을 구분한다.
4. 순수 run 항의 모든 타깃 후손에 π를 정의하고, 각각을 원본 유한 축약으로 투영한다.
   타깃의 새 공통 후손이 원본 JOIN으로 돌아오지 않으면 원본 단계 모의만으로 부족하다.
5. 전체 타깃의 임의 보조/혼합 항 CR은 순수 영역 시뮬레이션과 다른 문제다.
   모듈 조합을 쓴다면 C,S의 **합집합 의미에서 고정된 실제 관계**가 CR이고 commute하는지 증명한다.

D의 finite token 6입력은 이 요구를 유한 ground 전개로 처리한 제한 성공 후보다.
일반 p/빈 sort/재귀 바인더/kind 전체의 해결이라고 확대하지 않는 D의 결론에 동의한다.
