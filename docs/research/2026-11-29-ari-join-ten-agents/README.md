# Order-sorted CTRS → ARI JOIN: 10-agent 연구 결과

2026-11-29 KST. 작업트리 `/root/.codex/worktrees/fcd5/spectec-core`, 브랜치 `feat/rewrite-sorted-confluence`, HEAD `2b913d6c032afd066f09c42a76ef9a21396b4b58`.

**일반 번역의 실용적 해결은 아직 미완료다.** 가장 유망한 결과는 불변 구문 코드와 relational `run/step`에 대한 **단일 kind·비과적재 범위의 의미 보존/전체 CR 동치 증명 초안**이다. 모든 순수 run 후손과 새 JOIN 복호화를 다루고, 임의 혼합 타깃 항은 별도 고정 skeleton 논증으로 처리한다. 반례 공격에서는 이 정확한 스키마의 결함을 찾지 못했지만, 실제 생성기나 다중 kind·과적재까지 증명한 것은 아니다. 작은 전체 p 입력조차 서비스에서는 MAYBE/MAYBE였다.

이번 자체 웹 실행은 **24회, YES 7 / NO 7 / MAYBE 10**이다. 모두 120초 예산, 주 세션의 직렬 큐에서 수행했다. 최상위 명시적 TIMEOUT은 없어서 300초 재시도는 하지 않았다. 서비스 대조·속성 probe·반박 입력이 포함되어 있으므로 이 숫자는 번역 성공률이 아니다. **NO 두 건은 수학적 유한 증인과 충돌**한다. 서비스의 실제 NO와 타깃 기대 YES를 모두 보존하고, 원시 출력에서 서로 다른 원인 후보를 확인했다.

- [24회 결과와 입력·원시 증거](results.md), [서비스 판정 충돌 2건](service-discrepancies.md)
- [공통 의미/실패 기준](COMMON.md), [경계 사례별 증인과 검증 범위](coverage.md)
- [최종 보존·직렬성·해시 감사](validation.json), [전체 새 산출물 해시](artifact-manifest.json)

## 후보별 제안·교차 검토·판정

`미증명`은 결함 판정이 아니다. `제한적 성공`은 적힌 fragment/합성 쌍에만 해당한다. agent 독립 보고의 NOT-RUN은 작성 시점 상태이며, 주 세션의 최종 실측은 results.md가 기준이다.

| Agent / 후보 | 정확한 범위와 결과 | 교차 검토 | 실제 자체 웹 | 최종 분류 |
|---|---|---|---|---|
| [A 불변 코드+relational run](A/report.md) | 모든 변수 정적 가드, kind 문맥, 고정 typed ID, pure-data 역축약 불가능성. 순수 JOIN 동치 및 혼합 skeleton으로 전체 CR 동치 초안 | [D→A](D/review-A.md), [I→A/B](I/review-A-B.md), [보강 응답](A/review-response.md) | 전체 p 양/음 모두 MAYBE | **유망한 정리 초안**, 기존 frozen 계열의 증명 강화; 도구 검증 미완료 |
| [B 정적 증거/계산 분리](B/report.md) | 불변 code·유한 proof data; reach 두 팔을 같은 후손으로 검사. 일반 typing proof 필드의 완전한 exporter는 없음 | [E→B](E/review-B.md), [I→A/B](I/review-A-B.md) | split narrow NO 기대 / wide YES 기대 모두 MAYBE | 작은 정확 스키마의 **논증 진전**, 일반 혼합영역·실용성 미완료 |
| [C 전체 인자 profile 특수화](C/report.md) | 모든 변수 LHS-bound, 모든 열린 적법 치환에서 정확한 profile 보존. 재귀 sort는 유한 profile로 처리. 추가변수/프로필 변화를 허용한 변형은 반례 | [F→C](F/review-C.md) | 안정 재귀 쌍 YES/NO. profile-loss 반박 타깃 YES. head-cover 반박 타깃 MAYBE | **제한적 성공**과 **일반화 반박**을 분리 |
| [D 공유 환경](D/report.md) | 불변 유한 토큰의 조회값을 두 JOIN과 RHS에서 공유. 재귀 sort 전체 cover는 해결하지 않음 | [G→D](G/review-D.md) | binder 양성 MAYBE / 음성 NO | **유한 fragment 논증**, 전체 일반화 미증명; 기존 유한 치환과 같은 계열 |
| [E zipper/context](E/report.md) | 가역 focus 이동으로 양 문맥 축약과 kind 회복/소실 보존. 정확한 단항 ground 쌍은 혼합항 CR 논증도 보강 | [H→E](H/review-E.md) | v2 양/음 모두 MAYBE | **작은 fragment 논증**, 조건·추가변수·n-ary 일반화 미완료 |
| [F 열린 변수/identity](F/report.md) | object-variable 코드와 rule metavariable 구분; 하나의 고정 typed decode, 공유 치환 유지 | [I→F](I/review-F.md) | ground-empty sort 전체 양/음 MAYBE. ID 고정질의 probe YES/NO | **필수 보조 계약**, probe 성공을 전체 번역 성공으로 승격 안 함 |
| [G 계산/정적 모듈 조합](G/report.md) | 각 파일 자체 JOIN의 CR은 합집합 CR을 뜻하지 않음. 정적 의미를 반영한 C★와 고정 관계의 commute가 필요 | [J→G/H/I](J/review-GHI.md) | C 단독 YES, S 단독 YES; 합집합과 동형인 D 음성 NO | 단순 조합 **반박**. 유한 후보는 D와 **중복** |
| [H 직접 product JOIN/문헌](H/report.md) | 두 검사를 한 pair JOIN으로 묶어도 x=a split 증인 허용. 원전 정리들은 각 전제 밖의 일반 문제를 해결하지 않음 | [J→G/H/I](J/review-GHI.md) | target 예상 YES/YES, 실제 NO/YES; 첫 NO는 유한 증인과 충돌 | 직접 후보 **반박**, 서비스 **판정 충돌** 별도 기록 |
| [I 적대 반례](I/report.md) | 기존 unfold의 identity0 알파 이름 충돌 확인. 혼합항·반복변수·추가변수·상호 조건 순환 공격. 추상 frozen 반례는 미발견 | [J→G/H/I](J/review-GHI.md) | 순환 음성 NO; 다리 추가 양성도 NO로 판정 충돌. 알파 충돌 쌍은 NOT-RUN | **생성기 fidelity 반례**, 서비스 충돌. 추상 설계와 분리 |
| [J 근본 제약/fragment](J/report.md) | 일반 불가능성 근거 없음. frozen은 A와 같은 계열, 더 명시적 kind 가드. no-recovery 직접 가드는 별도 미완료 제안 | [A→J](A/review-J.md), [J 정정/회신](J/review-GHI.md) | 신규 J split은 NOT-RUN | frozen **중복·증명 초안**; no-recovery fragment **미증명** |

A–J 10개 agent를 동시 한도에 맞춰 여러 차례 실행했다. 각자 COMMON의 같은 의미/공격 기준을 받고 별도 A/…/J/ 경로에 초안을 저장한 뒤 다른 신규 보고를 읽도록 했다. 교차 검토 연결은 표에 모두 있다. 독립성은 **신규 보고 원문을 먼저 읽지 않고 초안을 작성하는 수준**이다. J에는 사후 검토를 위한 A 증명 방향 요약 메시지가 독립본 저장 전에 전달되었으므로 완전한 맹검 독립 재현이라고 주장하지 않는다. A/J가 같은 후보라는 사실도 성공 수를 늘리지 않고 중복으로 분류했다.

## 가장 유망한 정리 초안의 정확한 내용

[A 본문](A/report.md), [고정 변수·귀납·skeleton 보강](A/review-response.md), [J 독립 도식](J/report.md), [A→J](A/review-J.md)를 함께 읽는다. 지원 전제는 유한 서명과 sort poset, **하나의 kind**, 고유 arity와 선언, 과적재/AC/owise/내장 이론/전략 없음이다. 모든 규칙 변수는 선언 sort가 있으며 조건 전용·RHS 전용 추가 변수까지 빠짐없이 가드한다. source 영역은 모든 열린 kind 항이다.

```text
원본 열린 Z_(S,n) ↦ varS(num(n))        (고정된 전역 typed decode)
원본 f(t1,…,tn)   ↦ qf(Q(t1),…,Q(tn))

step(Q(l),Q(r)) → tt
  if 모든 원본 변수의 isSort(X)↓tt
     ∧ 모든 원본 조건의 run(Q(s))↓run(Q(t))

step(qf(…X…),qf(…Y…)) → tt
  if step(X,Y)↓tt ∧ 다른 인자들의 kind↓tt

run(X) → run(Y) if step(X,Y)↓tt
```

정적 typing/ID/kind recognizer는 오직 불변 q/var/숫자 자료를 검사한다. **모든 RHS root가 tt 또는 run**이므로 자료 d로 끝나는 축약 u→*d가 있으면 u=d다. 이 역고정성과 전체 유한 조건 증명 트리에 대한 상호 귀납으로 성공 step의 양 endpoint 순수성을 얻는다. 따라서:

```text
run(Q(s)) ↓target run(Q(t))  ⇔  s ↓source t
```

같은 공통 후손은 반드시 run(Q(u))라서 새로운 helper JOIN이 원본 비합류를 감출 수 없다. 이 방향으로 target CR⇒source CR을 얻는다. 반대 방향은 별도다. 임의 혼합항의 초기 최대 순수 run/성공 query 위치를 영구 hole로 고정하면 그 밖의 skeleton은 활성화되지 않는다. 각 query는 tt로, 각 run 성분은 원본 CR로 합쳐져 전체 target CR을 얻는다는 초안이다. 단순 국소 합류나 종료성 가정으로 대체하지 않았다.

이 논증은 명시된 추상 규칙에 관한 것이다. 기존 연구용 unfold의 정규식 ID 탐지 결함, 실제 IL→원본 관계, 다중 kind 및 과적재, 부분 서명 slicing에는 자동 적용되지 않는다. 다중 kind는 kind별 구문을 정의해야 하고, 과적재는 동일 원본 syntax를 선언별 다른 코드로 갈라 JOIN을 잃지 않도록 별도 증명이 필요하다. A와 J 작은 입력은 서로 다른 가드 수를 갖기 때문에 이름만 같은 입력으로 취급하지 않는다.

## 제한적 성공과 최소 반례

C의 profile fragment는 **조건 양변·RHS의 모든 변수까지 LHS에 있어야** 하고, 모든 적법한 열린 치환에서 LHS/RHS의 전체 정적 sort 집합이 정확히 같아야 한다. 각 기호는 모든 인자의 profile 벡터로 라벨한다. 이때 순수 후손과 JOIN 복호화로 target CR⇒source CR을 논증할 수 있다. 전체 target의 임의 혼합항 CR 역방향까지 자동으로 얻는 정리는 아니다. 재귀 B의 p 삭제 작은 쌍은 자체 웹 YES/NO를 얻었다.

이 조건을 제거한 고정 라벨의 작은 반례는 다음이다.

```text
A,B<Val; ca:A; db:B; p:A→A
ca→db
p(z:A)→z

원본: p(ca)→ca→db  및  p(ca)→p(db) [기약]  ⇒ NO
타깃: ca→db; pa(x)→x
      pa(ca)→pa(db)→db                         ⇒ YES
```

실제 타깃 YES는 [10번](web/10-profile-loss-unsound/response.txt)에 있다. parent 라벨이 내부 sort 소실을 반영하지 못해서 원본에는 없는 단계가 생긴다. 별도로 추가 변수가 LHS 밖에 있으면 parent profile 라벨로 그 치환 sort를 제한할 수 없다. F→C의 상수만 있는 반례가 이 경계를 더 줄인다.

H product JOIN 반례는 기존 split의 두 가드를 한 조건으로 묶어도 고쳐지지 않음을 보여준다. `pair(isA(a),b)→*pair(tt,b)←pair(tt,a)`라는 유한 증인이 있다. I의 생성기 반례는 `identity0:B`를 생성 ID로 오인해 `isB(identity0)`와 `idok(identity0)`를 동시에 요구한다. 원본 f(d)→a 가지가 사라지고, 변수 이름만 u로 바꾸면 돌아온다. **생성기 결함을 수정하지 않고** 정확한 기존 생성 결과를 I/alpha-*에 보존했다.

## 서비스 결과의 한계와 남은 장애물

[서비스 충돌 문서](service-discrepancies.md)는 다음을 구분한다.

1. H product의 뒤 Mace4 usable rules는 x=a 증인에 필요한 a→b,a→c를 빠뜨린다. 앞 Prover9는 전체 규칙으로 같은 조건의 성립을 이미 증명했다. 축소계의 모델은 원래 규칙을 복원하면 모델이 아니다.
2. I 양성의 normality 검사에는 ordinary JOIN과 별도의 context-sensitive JOIN 술어가 나타나며, 후자 연결 공리가 출력에 없다. 모델은 후자를 전부 false로 두어 실제 유한 단계가 있는 run(qa)를 기약으로 처리한다.

이들은 관찰된 입력과 서비스 출력의 충돌이다. 서버 소스의 정확한 결함 위치나 다른 버전의 동작까지 확정한 것은 아니다. 외부 판정은 UNVERIFIED-TOOL 수준으로 유지한다. MAYBE 자체는 반례가 아니다.

남은 핵심은 (a) 범위가 명시된 frozen 정리 초안의 정식화, (b) 다중 kind·과적재 확장, (c) 실제 생성기의 fresh 이름·모든 가드·모든 문맥 위치 검증, (d) 이 표현을 자체 웹이 실제로 판정할 수 있는지다. 이번 작은 p, 증거형 split, 열린 빈 sort, zipper 전체 입력의 양성은 모두 MAYBE라 도구 이용 경로는 아직 확보되지 않았다. 서비스 의미를 바꾸거나 checker를 교체해서 성공으로 만들지 않았다. 일반 불가능성도 주장하지 않는다.

J 사례 설명의 두 오류는 독립본을 보존하고 [A→J §5](A/review-J.md)와 J 회신에 정정했다. cat(a,nil)의 실패는 nil의 sort 때문이 아니라 첫 인자의 패턴 불일치이며, f(g(a))→q의 안쪽 경로는 두 단계다. 과거 kind-positive의 원본 기대값 NO 정정도 그대로 유지한다.

## 산출물과 보존

시작 시점의 변경·미추적 파일은 **609개**였다. [baseline.json](baseline.json), baseline-status.*에 경로·내용 해시와 HEAD/브랜치, tracked/cached diff 해시를 기록했다. 종료 감사는 이 609개 내용과 diff가 그대로인지 확인한다. 새 산출물은 이 연구 디렉터리에만 있다. 제품 코드 변경, 새 작업트리, 커밋, 실제 사양 업로드, 대형 스윕은 하지 않았다. 기본 체크아웃의 별도 AProVE 작업에는 신호를 보내거나 파일을 쓰지 않았고, 프로세스 시작/종료 스냅샷은 processes-start.txt / processes-end.txt에 보존한다.

전송 스크립트 ownweb.py는 해당 자체 웹 폼을 POST하고 증거를 보존하는 운반 도구다. syntax_audit.py는 ARI/COPS 직렬화·arity·변수만 비교하며 의미 checker가 아니다. validate_evidence.py도 파일 해시·요청·원시 판정·시간·보존만 감사한다. 로컬 대체 합류성 checker는 만들거나 실행하지 않았다.
