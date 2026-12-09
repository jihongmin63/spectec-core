# J 교차 검토 — G/H/I 및 A 정리 초안

작성: 2026-11-29 KST. `J/report.md`는 16:11:28 KST에 먼저 저장했고 `independent-sha256.json`의 SHA-256 `6a0760b64af9ca2663af3e801df0d63c89e9b21eb55c4e495349d229f5aa5014`로 고정했다. 이후 A/report.md, A/review-response.md, G/report.md, H/report.md, I/report.md, H/web-discrepancy.md 및 아래 원시 응답을 읽었다. 독립 보고·입력은 수정하지 않았다. 새 외부 요청, 새 checker, 제품/기존 생성기/git 변경은 없다.

## 0. 독립 보고의 두 사례 설명 정정

A가 검토 중 지적한 두 곳을 확인했다. 본문 해시를 유지하면서 여기서 정정한다.

- J/report.md §6의 cat(a,nil) 설명은 잘못됐다. 공통 서명은 `List<Text<Val`이며 nil:List이므로 `isText(qnil)↓tt`는 **통과**한다. cat(a,nil)이 막히는 이유는 첫 인자 a가 두 LHS의 nil/cons 패턴과 일치하지 않기 때문이다. J의 정적 recognizer 스키마 자체는 이 subsort를 정확히 반영한다.
- 같은 표의 f(g(a)) 경로에서 p는 바깥 root 한 단계, q는 `f(g(a))→f(b)→q`의 **두 단계** 후손이다. 따라서 번역 증인도 `run(qf(qg(qa)))→run(qf(qb))→run(qq)`다. 안쪽/바깥쪽 순서 보존 결론은 같지만 둘 다 직접 한 단계인 것으로 읽으면 틀리다.

이 두 정정은 frozen 관계 스키마나 data-rigidity 정리의 반례가 아니다. 설명 오류를 보존하고 별도 errata로 바로잡는다.

## 1. G: 모듈 조합은 문법 파일의 합성이 아니라 고정 관계의 합성

G의 핵심 경고와 유한 환경 예의 제한은 타당하다. 특히 다음 두 층을 분리한 것이 필요하다.

1. C 파일을 단독으로 해석한 최소 JOIN 관계와, C∪S에서 C 규칙이 만드는 관계는 일반적으로 다르다.
2. **이미 같은 관계로 고정된** C와 S라도, 각각 CR이라는 사실만으로 합집합 CR을 얻지 못한다. 혼합 peak의 commute가 필요하다.

G의 `compute-alone-negative`에서 valid(e)↓tt는 S 없이는 성공할 수 없어 조건부 start 규칙이 비활성이다. C 단독은 start→bad만 갖는 CR 관계이고 S는 valid(ec/ed)→tt인 CR 관계지만, 합집합은 start→proj(ec/ed)도 활성화해 bad/d 비합류가 생긴다. S가 C를 호출하지 않고 정의 root가 분리되어도 조건 활성화는 그대로 발생한다. 따라서 '두 파일을 각각 웹 YES 받았다'를 합집합 YES로 읽으면 안 된다.

또한 `a→b`와 `test(a)→tt,test(b)→ff`의 무조건 예는 조건 활성화 없이도 root/안쪽 overlap가 commute를 깨는 별도 증인이다. frozen 자료 검사라는 이유만으로 그 검사가 실제로 원본의 활성 자료를 읽지 않는지 생략할 수 없다.

유한 ec/ed 예의 C★에서는 정적 성공 cover를 먼저 정확히 증명했고 e를 두 실제 token으로 전개했다. 이때 C★의 ground JOIN 조건 안에는 S-redex가 없으며 S-redex의 인자 안에는 C★-redex가 없다. 따라서 **이 정확한 예**에서는 서로 떨어진 위치의 사각형 교환이 가능하다. 조건이 있는 C의 파일 단독 의미를 그대로 재사용한 것과 다르다.

Hindley–Rosen을 적용할 때 명시해야 할 전제는 같은 영역 D 위에 이미 고정된 두 관계, D의 두 관계에 대한 폐쇄, 각각의 CR, 모든 혼합 다단계 peak에 대한 `C* / S*` commute다. G가 인용한 정리는 이 관계 수준 결과다. 일반 frozen 환경·recursive sort·projection·조건의 상호작용을 이 유한 cover 결과로 해결한 것은 아니다. G도 그 일반화를 주장하지 않으며 이 제한은 유지해야 한다.

## 2. H: product JOIN은 동일 치환을 동기 경로로 만들지 못함

H의 direct product 반례는 단순 conjunction 반례보다 한 단계 더 강한 정확한 경계다.

```text
T = {a→b, a→c, isA(c)→tt,
     b→c if pair(isA(x),b)↓pair(tt,x)}
```

한 치환 x=a를 유지하면서도 다음 **하나의 JOIN**이 낮은 유도 높이에서 성립한다.

```text
pair(isA(a),b)→pair(isA(c),b)→pair(tt,b)
pair(tt,a)→pair(tt,b)
```

따라서 b→c가 실제 유한 단계가 되고 T의 관계는 무조건 U={a→b,a→c,b→c,isA(c)→tt}와 같다. U는 종료하고 a fork가 b→c로 닫히므로 임의 열린·혼합 target 항에서도 CR이다. 원본의 정적 x:A 제한은 이 타깃에서 지워져 원본 NO를 target YES가 가린다. pair가 자유 생성자이고 변수를 하나로 유지했다는 사실은 출현별 후손 선택을 동기화하지 않는다.

H의 'mutable 검사에 대한 불가능성'도 그 전제 안에서는 타당하다. E(a)→*E(c)와 문맥 폐쇄가 있으면, G_A[E(c)]→*tt를 인정하는 positive guard는 G_A[E(a)]→*tt도 인정한다. 이는 **원본 축약을 따르는 동일 표현을 positive 정적 검사 안에 넣는 계열**의 장애다. frozen Q, 상태/증명 자료, 관계식 인코딩까지 불가능하다는 정리가 아니다. J/A 후보는 검사 대상 Q(t)가 기약이므로 이 전제 밖이다.

### 원전 정리 적용범위의 독립 대조

직접 PDF를 열어 H의 주요 정리 위치와 전제를 확인했다.

- [Aoto–Toyama 1997](https://www.jucs.org/jucs_3_11/persistency_of_confluence/Aoto_T.pdf) Theorem 27은 many-sorted **무조건** TRS의 persistence다. §2.1의 규칙 양변은 같은 sort이며 비변수 LHS와 Var(r)⊆Var(l)를 요구한다. 일반 JOIN·extra RHS 변수·subsort/kind CTRS가 그 정리의 입력이 아니다.
- [Nishida–Sakai–Sakabe 2012](https://lmcs.episciences.org/669/pdf) Definition 5.7의 UJ는 양 조건항을 helper에 넣고 동일 후손을 비선형 패턴으로 맞춘다. Corollary 5.14는 LL join 3-CTRS의 **reduction soundness**다. 원본 서명 끝점 간 축약 반영을 helper 공통 후손의 JOIN 반영과 동일시하면 안 된다.
- [Gmeiner 2017](https://arxiv.org/pdf/1701.00638) Theorem 22는 right-stable **oriented DCTRS**이며 Useq(R)의 종료와 CR을 요구한다. Lemma 21이 JOIN soundness를 별도로 확보한 뒤 Lemma 20으로 CR을 반영한다. 원본 JOIN을 oriented로 바꾸어도 된다는 정리가 아니다.

H가 세 문헌을 현재 일반 order-sorted JOIN 인코더의 즉시 해법으로 적용하지 않은 판단에 동의한다. J/A의 frozen 정리도 이 문헌의 corollary라고 쓰지 않고 자체 불변식/귀납을 증명해야 한다.

## 3. I: 실제 생성기 결함과 추상 설계 공격을 구별

| I의 관찰 | 분류 | frozen 추상 정리와의 관계 |
|---|---|---|
| 원본 변수 identity0를 문자열 regex가 생성 ID로 오인 | 기존 `unfold.py`의 실제 freshness/문자열 후처리 결함 | 원본 NO 가지를 삭제하는 fidelity 실패. 정리의 disjoint/fresh scope 전제를 깨므로 정확한 추상 스키마 반례가 아님 |
| run(qp(isB(qd)))→run(qp(tt)) | 임의 mixed target의 정상 축약 | 모든 target 항을 원본으로 복호화한다는 과도한 주장 반박. **순수** run의 모든 후손 불변식은 반박하지 않음 |
| 두 조건의 상호 순환 | finite least 의미 검증 사례 | 유한 전체 증명 트리 귀납에서 엄격 감소가 필요함을 보여줌. self-cycle 한 개만 거부하는 검사로 대체 불가 |
| pair(x,x)의 각 복사본이 서로 다른 후손으로 감 | 정상 JOIN의 허용 경계 | 같은 최초 치환을 유지하되 경로까지 동일하게 강제하면 원본 관계를 잃음 |
| sort 상실 후 공통 후손으로 binder를 재바인딩 | oriented/정규형 재대입 최적화 공격 | 최초 정적 x=a를 모든 조건/RHS에서 유지해야 함. A/J는 한 코드를 끝까지 공유 |
| LHS sort 가드 생략 | raw erasure/잘못된 emitter의 실제 거짓 YES 구조 | kind-only p(c)를 잘못 줄여 원본 NO를 가림. 완전 frozen의 isB(qc)는 거부 |

identity0 원본의 r1에는 `isB(identity0)`가 붙어야지 `idok(identity0)`가 붙으면 안 된다. 생성 ID의 numeral 메타변수는 varS recognizer 규칙 내부의 별도 scope다. 실제 exporter가 global regex나 문자열 치환으로 이 둘을 합치면 수학 정리와 무관하게 알파 동치가 깨진다. 따라서 I 결과를 'frozen 일반 설계가 불건전'으로 읽어도 안 되고, '추상 정리가 맞으므로 emitter도 건전'으로 읽어도 안 된다. 별도 연결 증명이 필요하다.

I가 혼합항 반례를 든 강한 문장 `qf 머리 항의 내부에는 축약이 없다`는 확실히 거짓이다. A/J가 사용하는 문장은 재귀적으로 올바른 q/var/ID **순수 코드** 내부가 기약이라는 것이다. 혼합항의 외부 helper는 뒤늦게 순수 자료 인자를 얻지 못한다는 data rigidity 및 permanent skeleton 정리가 I의 추가 의무에 해당한다.

## 4. A: 전체 target CR 동치 정리 초안 검토

A/report.md와 더 명시적인 A/review-response.md를 읽었다. A와 J의 독립 frozen relational 초안은 같은 계열이다. J의 context 규칙에는 hole 양끝 kind 가드를, generic run에는 양끝 kind 가드를 더 넣었지만 A의 `step` 성공 순수성 정리로 이 가드가 자동 따라온다. 이 정확한 스키마 범위에서 두 규칙 집합의 관계는 같다고 판단한다. 새로운 별개 방법으로 세지 않는다.

현재 전제 아래 반례를 찾지 못했다. 특히 다음 네 부분이 일반해법 후보로서 유망한 근거다.

1. `u→*d`이고 d가 순수 코드/숫자이면 마지막 실제 edge의 RHS root가 tt/run일 수 없어 u=d다. 조건 의미를 미리 가정하지 않는 구문적 역축약 금지이므로 상호 귀납의 순환을 끊는다.
2. ID 복호화 D를 sort별 가산 변수 공급에 대해 한 번 고정한다. JOIN 양팔·추가 변수·서로 다른 hole에서 재선택하지 않는다. 따라서 '원본 열린항을 ground 코드로 표현'하는 것이 원본 ground-only 의미를 뜻하지 않는다.
3. Root/Ctx/Path/Join을 모두 포함한 **전체 유한 증명 트리 크기**로 상호 귀납한다. Step→Join→Path→Step가 돌아도 매번 진부분 트리로 내려간다. 조건 평가를 oracle로 취급하거나 path 길이만 재지 않는다.
4. 순수 run 관계 동치 후에도 임의 mixed target CR을 별도로 증명한다. 처음 한 번 선택한 prefix-free component hole과 skeleton을 끝까지 유지하고, tt/run 잔여 머리가 조상 활성화를 막는다. 원본 비종료에도 finite peak의 각 hole을 CR로 합치므로 Newman이나 종료를 몰래 가정하지 않는다.

이로써 **단일 kind/비과적재/고유 arity/무속성/모든 변수 가드/완전 서명/신선한 코딩/정확한 relational 규칙** 범위의 수학 정리 초안으로는 `CR(R)⇔CR(T)`를 받아들일 만한 논증을 제공한다. 이는 형식 인증이 아니며 코드 구현이 그 스키마와 일치한다는 사실도 아니다. 다중 kind/과적재로 완료 범위를 넓히지 않는다. 각 kind별 step/run/문맥 및 동일 syntax의 여러 typing 가지를 다루는 새 정의·증명이 필요하다.

도구 실용성은 별도다. A가 보존한 p 양음성의 실제 라벨은 MAYBE/MAYBE이고, J split 양음성은 NOT-RUN이다. 수학적 가능성과 현재 CONFident에서의 작은 대조 성공을 혼동하지 않는다.

## 5. 새 웹 충돌 두 건의 독립 원시 확인

주 세션이 저장한 파일을 읽었을 뿐 J는 제출/재실행하지 않았다. 두 응답 모두 첫 행이 NO이고 JOIN echo가 있으며 명시적 TIMEOUT이 아니다. 서비스 폼 라벨은 CONFident v1.0, 실제 바이너리 버전은 unknown이다.

### 5.1 H product 음성: 전체 이론과 usable-rule 모델 불일치

[web/21-tensor-split-negative/response.txt](../web/21-tensor-split-negative/response.txt):

- 106–110행 Prover9 usable rules와 130–136행 공리에는 a→b,a→c가 있다. 462행 THEOREM PROVED, 469행 feasible는 조건의 유한 성립을 확인한다.
- 627–629행 뒤 Mace4 usable rules 및 645–658행 실제 입력에서는 a 두 규칙이 없다. 조건부 b→c와 isA(c)→tt만 남기고 b/c의 공통 후손 존재를 부정하는 모델을 찾는다.
- 753–780행 모델은 b=0,c=1이고 →,→*,↓가 identity다. 이 **같은 모델**에 빠진 a→b,a→c를 되넣는 확장은 불가능하다. a 해석이 동시에 0과 1이어야 하기 때문이다.

따라서 이 모델은 전체 입력에서 b,c non-JOIN의 인증이 아니다. H의 명시적 x=a 증인과 U 관계 동치 증명은 유지된다. 추가변수 증인에 필요한 규칙을 usable pruning이 놓친 것이 유력 설명이지만 서버 구현/원전 해당 알고리즘을 감사하지 않았으므로 구현 함수·버전 결함으로 단정하지 않는다.

### 5.2 I mutual-cycle 양성: ordinary와 cs JOIN 공리의 분리

[web/24-mutual-cycle-positive/response.txt](../web/24-mutual-cycle-positive/response.txt):

입력 19–23행에는 무조건 `run(qc)→run(qd)`가 있다. 따라서 0회/1회로 `run(qc)↓run(qd)`이고 조건부 `run(qa)→run(qb)`는 유한하게 발화한다. start의 qa/qb peak는 닫힌다. 이 ground 계의 모든 redex는 같거나 disjoint이고 종료하므로 전체 target 수학적 기대 YES다.

그런데 뒤 749행 `Different Ground and Normal ...` 절차는 `∃z. run(qa) \\→ z`를 부정하는 Mace4 모델로 normal을 주장한다(778,823–824행).

- 실제 가정 805–821행은 ordinary `→`, `→*`, `→*←`와 별도 cs `\\→`, `\\→*←/`를 사용한다.
- csreplacement 813행은 **cs JOIN**을 전제로 run(qa)의 cs step을 낸다. 하지만 818–820행 reflexivity/transitivity/joinability는 **ordinary** 관계에만 주어진다. 이 입력 구간에는 cs JOIN을 닫는 대응 공리나 ordinary/cs 연결이 없다.
- 모델 899–905행은 cs JOIN을 전부 false, ordinary JOIN을 전부 true로 둔다. cooked 모델 960–968행은 run(qa)에 해당하는 원소 0의 모든 cs step도 false다. 이는 출력 가정은 만족하지만 의도한 full replacement map의 finite JOIN 의미와 다르다.

따라서 raw에 있는 이 normality 모델은 명백한 유한 run(qa)→run(qb)를 거부하는 실제 JOIN 관계의 모델이 아니다. 서버 내부의 정확한 공리 생성 경로 원인은 미감사다. ordinary/cs 공리 연결 누락이 가장 직접적인 설명이며, 기존 라벨 NO를 덮어쓰지는 않는다.

### 현재 해석

이 두 건은 **특정 입력에서 수학적 유한 증인과 서비스 top-level 판정이 충돌한다는 확인**이다. product 번역 실패는 그대로이고, mutual 양성의 유한 의미도 그대로다. 원본 의미나 기대값을 웹 출력에 맞춰 바꾸지 않는다. 동시에 이 관찰만으로 모든 서비스 결과가 틀렸다고 확대하지 않는다. 기존 `UNVERIFIED-TOOL` 및 원본 자동 YES 금지 정책을 강화할 구체 근거이며, checker 수정/자체 대체의 승인으로 해석하지 않는다.

## 6. 제출 상태

- 독립 보고·합성 split 17/18규칙 ARI/COPS/source 7개는 해시 고정 후 그대로다.
- 기존 `probe.convert`를 import하여 ARI 두 개를 변환한 COPS가 동봉 COPS와 **바이트 단위 동일**함을 확인했다. `syntax-validation.json`에 기록했다. 의미 판정이나 도구 입력 수용 검사는 아니다.
- 이 파일은 G/H/I 요청 교차 검토 및 A 정리 초안 검토, 두 새 웹 충돌 원시 확인을 합친 후속 산출물이다. 연구 결론은 제한 전제 아래 유망한 frozen relational 정리 초안이며, 제품 구현·일반 order-sorted 전체 지원·도구 검증 성공은 아니다.
