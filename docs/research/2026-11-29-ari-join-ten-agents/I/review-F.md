# I → F 교차 검토

작성 2026-11-29T16:05:57.892520+09:00. I/report.md를 저장한 뒤 F/report.md 및 `shared-blocked.ari`, `empty-open-positive.ari`를 읽었다. 새 도구 판정/의미 checker는 실행하지 않았다.

## 판정

F의 **명시된 작은 입력 및 변수 층 계약을 반박하는 반례는 찾지 못했다.** 이는 일반 frozen 정리 인증이 아니다. 도식 변수 Q̂와 원본 대상 변수의 ground 코드 Qρ를 나눈 점은 새 JOIN/치환 검토에 필요한 전제다. 전체/제한 영역과 고정 질의 probe를 구분한 주장도 유지해야 한다.

## 공격 1: 빈 sort의 열린 변수를 지우기

정확한 원본 `S<V; f:S→V; a,b:V; f(x:S)→a,b`에서 S ground 항이 없다는 이유로 f 규칙을 삭제하면 `f(Z:S)→a,b`의 원본 NO가 숨는다. F의 정확한 step 규칙은 `qf(varS(N))`를 가지므로 이 공격에 성공하지 못했다.

실제 유한 증인 `N=iz`:

```text
idok(iz)→tt
step(qf(varS(iz)),qa)→tt
step(qf(varS(iz)),qb)→tt
run(qf(varS(iz)))→run(qa),run(qb)
```

음성의 양 끝은 기약이다. 양성의 추가 step(qa,qb)로 run(qa)→run(qb)이며 포크가 닫힌다. F가 제시한 `f(f(Z:S))→f(a)→f(b)`도 바깥 sort 매칭 없이 안쪽 문맥 축약만으로 가능한 정상 경로다. 이 경로는 innermost 강제 주장이 아니다.

## 공격 2: 두 JOIN에서 추가 변수를 다시 고르기

F 원본 `c,d:S` 기약, `start→bad`, `start→good if c↓x:S ∧ d↓x:S`에서 조건별 다른 x를 고르면 x1=c,x2=d로 잘못 good 분기가 생긴다. 실제 파일은 동일 타깃 변수 x를 두 run(x)에 공유한다.

isS(x) 성공의 역상은 이 작은 서명에서 qc,qd,varS(N)뿐이다. qc는 둘째 JOIN에 실패, qd는 첫 JOIN에 실패, varS(N)는 양쪽 상수와 다르며 기약이다. 보조 항을 x로 넣어도 정적 술어가 성공할 수 없다. 따라서 blocked good 규칙은 모든 혼합 치환에서 불가능하며, 이 공격은 실패했다.

`d` 한 위치를 `c`로 바꾼 enabled는 x=qc의 두 반사적 JOIN으로 실제 run(qgood)/run(qbad) peak가 생긴다. 조건 공유를 검사하는 좋은 대조지만 일반 JOIN 보존을 이것만으로 검증할 수 없다는 F의 제한은 정확하다.

## 공격 3: 숫자 ID만 같으면 sort도 같다고 처리하기

`varA(iz)`와 `varB(iz)`를 같은 원본 변수로 복호화하면 incomparable sort 매칭을 깨뜨린다. F는 변수 identity를 `(declared-sort,ID)` 쌍으로 고정하고, 원본 동일 변수의 선언 sort를 출현 문맥에 따라 바꾸지 않는다. 따라서 공격에 필요한 동일시를 하지 않는다.

F의 단일-kind 가산 변수 공급 전제에서는 canonical 원본 변수 `Z_(S,n):S`를 택해 모든 유효 코드가 같은 환경에서 복호화되게 만들 수 있다. 원본 변수 이름 하나를 문맥 sort에 따라 varSuper로 바꾸거나, peak 양쪽에서 ρ를 독립적으로 다시 고르는 구현은 이 전제 밖이다.

## 공격 4: mixed ID와 자유 타깃 변수

`varS(idok(iz))→varS(tt)`는 실제 타깃 경로지만 양쪽 모두 유효 변수 코드가 아니다. idok 가드가 있는 실제 파일은 이 항을 S 코드로 승인하지 않는다. `varS(N)`의 N이 타깃 자유 변수인 경우도 idok(N)가 기약이라 승인되지 않는다. 원본 열린 변수는 이것이 아니라 ground `varS(iz)`다.

이 distinction을 지우면 "열린 변수는 다 거부하는 번역"이라는 잘못된 반박과 "모든 varS(...)는 정적 데이터"라는 잘못된 순수성 주장이 동시에 생긴다. F 본문은 이를 구별한다.

## 공격 5: Qρ의 일반 치환 등식을 과장하기

F가 거부한 등식 `Qρ(t)θ=Qρ(tσ)`는 실제로 t=Z:S, σ(Z)=c에서 거짓이다. 왼쪽 varS(iz)는 ground라 θ가 바꿀 수 없고 오른쪽은 qc다. F가 실제 요구한 등식 `Q̂(t)θ=Qρ(tσ)`는 θ(Xx)=Qρ(σ(x))라는 한 치환 정의로 구조 귀납 가능하다. 이 지점에서 반례는 없다.

추가 변수 σ(x)에 새 열린 변수가 들어갈 때에는 같은 finite peak 및 모든 조건 증거의 변수들을 함께 수용하는 ρ 확장이 필요하다. F는 이를 명시했으므로 양쪽 JOIN 팔을 서로 다른 ID 환경으로 복호화하는 오류를 범하지 않았다.

## 남겨야 할 제한

- 작은 양성 전체 타깃 YES 논증은 실제 고정 unary/constant 서명에 한정한다. 일반 비종료 원본에 Newman 논증을 적용해서는 안 된다.
- ID probe의 원본 전체는 언제나 NO이고 서로 다른 ID의 한 고정 질의만 막힌다. 타깃 probe YES를 원본 YES로 읽으면 안 된다.
- 실제 전개 생성기의 이름 처리까지 F의 변수 계약으로 검증된 것은 아니다. I/report.md의 원본 변수 `identity0` 충돌은 바로 이 구현 연결층 반례다. 구조적 fresh 변수와 그 변수의 명시적 역할을 써야 한다.
- 일반적인 전체 target CR의 반대 방향은 F가 미완료로 두었으며 이 검토도 인증하지 않는다.

새 파일은 I/review-F.md뿐이며 F의 파일은 수정하지 않았다.
