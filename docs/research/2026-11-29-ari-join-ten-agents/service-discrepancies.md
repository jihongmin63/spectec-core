# 자체 웹 판정과 유한 JOIN 증인의 충돌 2건

2026-11-29 KST. 원본 의미, 입력, 원시 출력, 판정을 바꾸지 않았다. 이 문서는 checker 수정이나 대체 실행이 아니다. 실제 관찰과 내부 원인에 대한 추론을 구분한다. 두 입력 모두 HTTP 200이며 출력은 입력 규칙과 JOIN 표기를 echo한다. 명시적 TIMEOUT이 아니므로 재실행하지 않았다.

## 21: product JOIN — 원본 NO, 타깃 수학적 YES, 서비스 NO

정확한 4개 타깃 규칙은 [ARI](web/21-tensor-split-negative/input.ari), [COPS](web/21-tensor-split-negative/input.cops)에 있다.

```text
a→b; a→c; isA(c)→tt
b→c if pair(isA(x),b) ↓ pair(tt,x)
```

한 치환 x=a로 조건의 두 팔은 다음과 같다. 조건부 b→c를 사용하지 않으므로 유한 최소 조건 유도의 순환 문제가 없다.

```text
pair(isA(a),b) → pair(isA(c),b) → pair(tt,b)
pair(tt,a) → pair(tt,b)
```

따라서 실제 b→c가 존재한다. 이 타깃의 관계는 U={a→b,a→c,b→c,isA(c)→tt}의 문맥 폐쇄와 같다. 모든 조건부 단계는 U의 단계이고, 추가된 U의 b 단계는 위 증인으로 언제나 가능하다. U는 종료하며 유일한 비자명 overlap a→b,c는 b→c로 닫힌다. 임의 열린/혼합항도 합류다. H 후보는 원본 비합류를 숨기는 잘못된 번역이다. 서비스 NO가 원본 NO와 우연히 같다고 이 번역이 올바른 것은 아니다.

[원시 text](web/21-tensor-split-negative/response.txt)의 관찰:

- 106행 이후 Prover9에는 a→b,a→c가 포함된다. 469행은 조건이 feasible이라고 결론낸다.
- 627행 이후 비합류 검사의 `Usable Rules`에는 조건부 b→c와 isA(c)→tt만 남고 a 두 규칙이 없다.
- 그 축소계의 Mace4 모델로 b/c JOIN을 infeasible이라 하고 786행은 전체를 not confluent라고 결론낸다.

**추론:** 추가 변수 x=a가 조건에서 사용하는 규칙을 이 usable-rule 축소가 잃은 것이 충돌의 직접 원인으로 보인다. 서버 소스나 실행 파일을 검사한 것은 아니므로 내부 구현 위치까지 확정하지 않는다. 축소계의 비합류를 원래 입력의 비합류로 승격할 수 없다는 것은 위 유한 증인으로 확인된다.

원시 HTML SHA-256: `6b8794ce0ce1d2415edad6d56e07502d50d2ad2c1d6e5834dd75cb2c42077ed8`.
[H 독립 재검토](H/web-discrepancy.md)도 함께 읽는다.

## 24: 무조건 다리를 추가한 상호 순환 — 원본/타깃 수학적 YES, 서비스 NO

정확한 5개 타깃 규칙은 [ARI](web/24-mutual-cycle-positive/input.ari), [COPS](web/24-mutual-cycle-positive/input.cops)에 있다.

```text
run(qstart)→run(qa)
run(qstart)→run(qb)
run(qa)→run(qb) if run(qc)↓run(qd)
run(qc)→run(qd) if run(qa)↓run(qb)
run(qc)→run(qd)
```

마지막 무조건 규칙으로 run(qc)↓run(qd)가 먼저 성립한다. 따라서 run(qa)→run(qb)가 유한하게 발화하고 start의 포크가 닫힌다. 이후 나머지 조건부 규칙은 이미 있는 c→d 단계만 추가한다. 실제 관계는 위 start 두 규칙과 무조건 a→b,c→d의 ground TRS와 같다. 이 ground TRS는 종료하고 start의 유일한 비자명 포크가 닫힌다. proper subterm에는 redex가 없고 임의 문맥의 서로 떨어진 단계는 교환하므로 임의 열린/혼합 타깃 항까지 합류한다.

[원시 text](web/24-mutual-cycle-positive/response.txt)의 관찰:

- 299행은 run(qc)↓run(qd) 조건 feasible, 615행은 다른 조건 feasible을 보고한다.
- 749행부터 `InfChecker Different Ground and Normal No Conditions CCP Terms Procedure`가 run(qa)/run(qb)를 normal이라고 판단하는 경로다.
- 805행부터 Mace4 assumptions에는 ordinary `->`, `->*`, `->*<-`와 별도 `\->`, `\->*<-/`가 나타난다. `\->*<-/`를 일반 JOIN이나 그 자체의 closure로 연결하는 공리는 출력 목록에 없다.
- 899행 이후 모델은 `\->*<-/`의 네 값을 전부 false로 둔다. 1125행 이후의 두 번째 모델도 같다. 1205행이 최종 not confluent다.

**추론:** 별도 context-sensitive JOIN 술어의 의미 연결 누락이 이 normality 부정 모델을 허용한 것으로 보인다. `run 1`은 유일한 인자 위치를 허용하는 map이며, 요청한 의미에서 run(qa)는 위 유한 단계 때문에 실제로 기약이 아니다. 서버 내부 원인 전체를 확정하거나 다른 버전/모드의 결함으로 일반화하지 않는다.

원시 HTML SHA-256: `65fef5e5ca139015ece181d0ca785c6a93b4c1bcbc03ed35a7b821c8722b063c`.
J의 [교차 검토](J/review-GHI.md)가 이 충돌의 독립 확인을 포함한다.

## 판정 사용 규칙

원시 NO는 그대로 NO로 집계하고, 타깃의 수학적 기대 YES도 그대로 보존한다. 불일치를 성공/실패율에 흡수하지 않는다. 나머지 YES/NO를 자동으로 취소했다는 뜻은 아니지만, 이 서비스의 결과를 독립 증명 인증서처럼 사용하지 않는다. MAYBE 10건은 별개로 미증명이며 결함 증거가 아니다. 이 연구에서는 요청된 자체 웹만 사용했고 checker를 수정·교체하지 않았다.
