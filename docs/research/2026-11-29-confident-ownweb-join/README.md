# ARI JOIN 번역 — CONFident 자체 웹 후속 연구

2026-11-29 KST. 작업트리 `/root/.codex/worktrees/fcd5/spectec-core`, 브랜치
`feat/rewrite-sorted-confluence`, 시작 HEAD `2b913d6c032afd066f09c42a76ef9a21396b4b58`.
제품 구현이 아닌 합성 입력 연구다. 최종 실행표는 `validation.json` 및 `results.md`에 있다.


## 결과 요약

**작은 제한 사례의 성공 후보는 확보했지만, 일반 ARI JOIN 번역은 아직 해결하지 못했다.**

| 검증 대상 | 자체 웹 결과 | 결론 |
|---|---|---|
| 일반 JOIN 서비스 대조 | YES / NO | 자체 웹 실행·JOIN 수용 확인 |
| 불변 코드 split, 보조 규칙 제거 | 음성 NO / 양성 YES | 기존 split-witness 반례 비은폐 확인 |
| 유한 A 직접 치환, 후속 JOIN/RHS | 양성 YES / 음성 NO | 해당 서명의 공유 치환·일반 JOIN 확인 |
| 유한 A 반복 변수 | 불일치 YES / 일치 NO | 독립 a 포크 없이 반복 변수 대조 통과 |
| 빈 sort의 열린 항, 전체 frozen | NO | `f(Z:S)→a,b` 포크가 사라지지 않음 |
| p·kind·양 문맥의 정상 step 8개 | 조건 feasible, probe NO | 정상 동작 묶음 확인; 원본 합류 NO라는 뜻 아님 |
| kind 금지 질의 3개 | YES | 잘못된 List 승인과 잘못된 cat 단계 차단 |
| p 금지 질의, 3+4 분할 | YES / YES | 잘못된 sort·다른 변수 ID·보조 기호 대입 차단 |
| 전체 frozen 바인더 / p / kind | 바인더 MAYBE/NO, p MAYBE, kind MAYBE | 일반 후보 성공 요건 미충족 |

총 22회 직렬 실행: YES 8 / NO 7 / MAYBE 7. 서비스 대조와 속성 probe를 포함한
수치이므로 원본 22개의 합류성 판정 수가 아니다. 모두 120초 예산이며 명시적
TIMEOUT 응답은 없어 300초 재시도는 하지 않았다. 제출 시간은
2026-11-29 14:28:07–14:57:42 KST다.
p 금지 질의와 그 분할 대조의 상세 결과는 아래 경계 절 및 `results.md`에 구분한다.
전체 frozen의 MAYBE를 의미 결함으로 해석하지 않는다. 제품 구현·원본 YES 승격은 하지 않는다.

## 목표와 판정 범위

정적 sort 치환, sort 없는 kind 항의 문맥 축약, 추가 변수의 공유 치환,
대칭적인 일반 JOIN, 열린 원본 항을 보존하는 `(format CTRS join)` 번역을 찾는다.
원본 의미와 기존 전역 membership 가드 실패는
`../2026-11-28-guarded-confluence-soundness.md`를 따른다.

이번에 실제 실행한 서비스는 **CONFident 자체 웹**
<http://zenon.dsic.upv.es/confident/>이며 ARIWeb가 아니다.
`form.html`과 `fetch.json`에서 폼 라벨 `CONFident v1.0`, COPS 입력,
`/cgi-bin/confident.cgi`, 기본 120초·최대 300초를 확인했다.
실행 바이너리의 정확한 버전·해시와 독립 증명 인증은 확보하지 못했다.
모든 판정은 `UNVERIFIED-TOOL`, 타깃 결과다. 제품의 원본 YES 승격 정책은 그대로다.

ARI를 COPS로 옮길 때 `(format CTRS join)`을 `(CONDITIONTYPE JOIN)`으로,
`(= s t)`를 `s == t`로 바꿨다. 함수 arity와 변수 이름, 모든 규칙, 조건 순서와
동일 변수 출현을 보존한다. `audit.py`는 COPS 항을 별도로 파싱해 ARI의
규칙 AST와 대조하며, COPS에서 추론되는 함수 arity 집합도 ARI 선언과 대조한다.
감사 중 발견한 미사용 ARI 선언 9개 파일의 차이는 선언만 제거해 정리했다.
정리 전 파일은 `.ari.before-signature-trim`, 변경 해시는 `signature-alignment.json`에
보존했다. **제출한 COPS 바이트는 바뀌지 않았다.** 최종 `.ari`가 실제 제출과
동일한 규칙·변수·조건·서명의 입력이다.

## 아이디어 1: 불변 코드와 run, 사용하지 않는 보조 규칙 제거

기존 frozen 실험의 한 층 바인더 전개 입력을 우선 **변경 없이** 자체 웹에
제출했다. 원본 항은 축약되지 않는 `qf` 코드이며, 원본 변수 `Z:S`는
`varS(iz)`, `varS(isu(iz))` 등 서로 다른 자연수 ID 코드다.
정적 sort 판정 `isS`는 이 불변 코드의 선언 구조를 검사한다.
원본 축약은 `run(Q(t))`에서만 이루어진다.

### 작은 원본

```text
A < Val; a,b:Val; c:A
 a → b
 a → c
 b → c if b ↓ x:A
```

원본의 A 항은 c 또는 열린 A 변수다. 최소 유도 의미에서 b는 기약이고
어느 A 항과도 JOIN하지 못한다. 따라서 a의 두 분기는 합쳐지지 않는다.
양성은 무조건 `b→c` 하나만 추가한다.

### 실제 ARI 규칙과 제출 입력

`split-negative-unfolded-pruned.ari`의 실행 규칙은 다음 여섯 개다.
선언까지 포함한 파일과 같은 이름의 `.cops`를 함께 보존했다.

```lisp
(rule (idok iz) tt)
(rule (idok (isu x)) tt (= (idok x) tt))
(rule (run qa) (run qb))
(rule (run qa) (run qc))
(rule (run qb) (run qc) (= (run qb) (run qc)))
(rule (run qb) (run qc)
      (= (run qb) (run (varA identity0)))
      (= (idok identity0) tt))
```

양성에는 `(rule (run qb) (run qc))` 하나가 추가된다.
`x=c`와 `x=varA(i)`는 한 층의 완전한 정적 A 머리 분할이다.
열린 가지를 버리거나 유한 ground 치환만 나열하지 않았다.

원래 21/23개 규칙에서 6/7개로 줄였다. `run` 규칙의 좌우·조건에서 출발해
참조되는 정의 머리를 닫으면 이 예에서는 `run,idok`만 남는다.
`step,isA,isVal,kind` 규칙은 run의 계산에 필요하지 않다. `pruning.json`에 기록했다.
**추가 변수가 있는 모든 CTRS에 일반적인 도달성 pruning 정리를 적용한 것이 아니다.**
이 두 예에서는 유일한 추가 변수 identity0가 idok로 유한 ID에 제한됨을
별도로 확인했다. 모든 보조 머리의 결과가 tt 또는 run이므로 보조 항은
iz/isu ID나 순수 q/var 코드로 변하지 못한다.

### 실측과 새 JOIN 검토

변경 없는 음성은 MAYBE, 양성은 YES였다. 보조 규칙을 제거한 쌍은
**음성 NO / 양성 YES**를 얻었다. 정확한 시간과 요청은 실행표에 있다.
음성 원시 출력의 비합류 증인은 `run(qb), run(qc)`이고, 공통 후손 존재가
infeasible이라는 Mace4 근거가 포함된다. 양성은 실제 `run(qb)→run(qc)` 경로다.
따라서 이 작은 쌍은 실제 수용·기대 판정·원본 비합류 비은폐를 모두 확인했다.

`qa` 자체는 축약되지 않으며 정적 A 코드도 아니다. 기존 공격 `x=a`는
머리 분할 어디에도 들어가지 않는다. 또한 `run(qb)`의 후손은 qb/qc 코드
형태뿐이고 `run(varA(i))`로 변하지 못한다. 자기 JOIN 조건은 더 작은 유도에서
b→c가 없는 한 스스로 발화하지 못한다. 따라서 새 JOIN으로 원본의 분기를
숨긴 것이 아니라 원래 불가능한 JOIN을 불가능하게 유지한 것이다.

미사용 선언을 제거한 최소 split 타깃에는 varVal이 없다. 이 상수 전용 원본의
Val 열린 변수는 모두 기약이라 peak를 만들지 않는다. 필요하면 각각 서로 다른
타깃 자유 변수로 옮겨 run(Z)로 둘 수 있으며 어떤 ground run 규칙에도 맞지 않는다.
조건에 들어가는 A 열린 변수 가지는 varA(i)로 실제 남겨 검사했다. 이를 일반
인코더의 모든 sort 변수 코드가 보존됐다는 주장으로 확대하지 않는다.

이 결과는 **split 사례의 성공**이다. 일반 재귀 sort, 함수 문맥, 모든 좁은
바인더, kind 문제까지 해결했다는 결론이 아니다. 120초 응답 하나로 보조 규칙이
과거 모든 실패의 유일한 원인이었다고도 주장하지 않는다.

## 아이디어 2: 좁은 sort의 유한 머리 분할을 원본 규칙에 직접 적용

`finite_cover.py`는 별도의 제한된 후보를 만든다. 해당 합성 서명에서 A 항이
유한 상수 집합 또는 열린 변수라는 점을 사용하고, 열린 변수가 해당 JOIN의
상대와 합쳐질 수 없음을 **사례별로 논증한 뒤** 그 가지를 제외한다.
이는 모든 원본 열린 항을 제외하는 ground-only 번역이 아니다.
선언에 재귀 A 생성자가 있거나 그 불가능성을 증명하지 못하면 이 방법을
그대로 적용할 수 없다. 새 범용 exporter는 작성하지 않았다.

좁은 바인더 양성 원본은 다음과 같다.

```text
A < Val; b,start,ok:Val; c,d:A; h:A→Val
 b→d; c→d; h(c)→ok; h(d)→ok
 start→x if b↓x:A ∧ h(x)↓ok
```

b와 c는 d에서 JOIN하지만 b→*c는 불가능하다. 두 조건과 RHS에서 같은 x를
공유하며, 방향 조건으로 바꾸지 않았다. A 반환 연산자는 상수 c,d뿐이다.
열린 A 변수는 기약이고 b의 후손 b,d와 다르므로 열린 가지는 불가능하다.
남는 실제 조건 규칙은 다음이다.

```lisp
(rule start c (= b c) (= (h c) ok))
(rule start d (= b d) (= (h d) ok))
```

음성에는 `start→bad` 하나를 추가한다. 불변 코드의 전체 실행 버전도
`binder-control-{positive,negative}-unfolded.*`로 별도 제출 대상으로 보존했다.
두 표현의 측정값을 같은 컬럼에 합치지 않는다.

반복 변수 대조는 독립적인 a 포크를 제거했다.
`start→bad`와 `start→good if pair(d,e)↓pair(x:A,x)`에서는 조건이 불가능하다.
한 위치의 e만 d로 바꾼 입력에서는 x=d로 조건이 성립하여 비합류가 된다.
`finite-repeated-{blocked,enabled}`는 각각 YES/NO가 기대값이다.
같은 x를 두 변수로 쪼개지 않았으며, 열린 x도 두 항에 동시에 대입된다.

이 세 서명에서는 남은 규칙에 변수가 없다. 단일 kind의 임의 문맥에서
동일한 ground 규칙을 적용하므로, 열린 원본 항의 문맥 축약도 그대로 대응한다.
소스의 추가 변수는 정적 A 머리 전개와 불가능 가지 증명으로 모두 처리했고,
타깃에는 그 이외 치환으로 새 JOIN을 만들 여지가 없다. 이 논증은 **이 유한
A 서명들**에 한정되며 p:B→B 같은 재귀 sort에는 적용되지 않는다.

각 `.scope.json`에는 이 제한과 열린 가지 제거 근거가 있다.
직접 치환한 바인더는 양성 YES/음성 NO, 반복 변수는 불일치 YES/일치 NO를
자체 웹에서 확인했다. 이 두 쌍은 모두 실제 JOIN 출력과 최종 증명이 있다.
실행하지 않은 파일을 성공 사례로 세지 않는다. 실제 제출 여부는 실행표로 구분한다.

## p·보조 기호·kind·문맥 축약의 별도 경계 검사

새 자체 검사기를 만들지 않았다. 이전 생성기의 **실제 정적 술어 + step 규칙**을
p/kind/branches에서 추출하고 기호에 P/K/B 접두사만 붙였다. 원본 조건이 없는
세 계이므로 이 부분에는 run 규칙이 필요 없다. `verify_fragments.py`가 정확한
복사를 검증한다. 이 fragment는 원본 합류성의 번역이 아니라 실제 번역의
특정 step/정적 질의가 성립하는지 외부 도구로 확인하는 입력이다.

`probe→good`에 다음 가지를 더했다.

- **8개 정상 질의를 모두 조건으로 가진** `probe→bad`: 기대 NO.
  웹 증명에서 `<bad,good>`의 모든 조건이 feasible임을 확인해야 통과다.
- **10개 금지 질의 각각을 조건으로 가진** `probe→bad`: 기대 YES.
  한 개라도 성립하면 기약 good/bad 포크가 생기므로 전체 YES가 모두 차단됨을 뜻한다.

`boundary-queries.json`에 전체 항을 보존했다. 각 금지 질의의 규칙상 거부 근거는
`boundary-obligations.md`에 따로 적어 실제 웹 판정과 구분했다.

실측은 다음과 같다. 정상 8개 conjunction은 29.274초에 NO이며, 원시 출력에
`<bad,good>`의 **Feasible conditions**로 8개 전체가 표시된다.
금지 10개 전체는 MAYBE였다. kind 3개만 분리하면 YES 97.902초였다.
p 7개는 분리 후에도 MAYBE, 미사용 보조 규칙을 26→15개로 줄여도 MAYBE였다.

마지막으로 **동일한 의미 규칙 7개를 유지하면서 probe 조건만** sort/ID 3개와
보조 기호 4개로 나눴다. 각각 **YES 68.726초 / YES 88.267초**를 얻었다.
`verify_fragments.py`는 의미 규칙이 동일하고 두 묶음의 합이 원래 7개 조건과
정확히 같음을 확인한다. 따라서 명시한 정상 8개와 금지 10개 질의는 모두
기대 결과를 확보했다. 묶음 크기를 줄인 것이 이번 입력의 증명 가능성을 개선했다는
실측이며, 이전 MAYBE가 전부 시간 초과였다는 추측으로 재분류하지 않는다.

이것은 **추출한 step/정적 fragment에 대한** 검증이다. 전체 run이 있는 p
시스템의 합류성은 여전히 MAYBE다. fragment 성공을 전체 번역의 성공으로
승격하지 않는다.


| 종류 | 확인할 질의 |
|---|---|
| p 정상 | p(d:B)→d, p(Z:B)→Z |
| p 거부 | p(c:A), p(Z:A), 서로 다른 변수 ID로 바꾼 RHS |
| 보조 기호 거부 | tt, isB(d), run(d), varB(tt)를 B 대입으로 사용 |
| kind 회복 | cons(a,cat(cons(b,nil),nil))의 두 단계와 최종 List |
| kind 실패 | cons(a,cat(a,nil))의 kind는 승인, List는 거부; cat(a,nil)→a 거부 |
| 회복 전 | 첫 kind-only 항을 List로 승인하지 않음 |
| 양 문맥 | f(g(a))→p와 f(g(a))→f(b)를 둘 다 승인 |

복사한 `kind-positive.source.json`의 과거 expected=YES와 파일명은 그대로 보존했다.
이미 이전 연구에서 정정된 실제 기대값 NO를 `expectation-corrections.json`에
명시했다. 입력 규칙은 바꾸지 않았다.

이 원본 cat/cons 계는 전체 kind 영역에서 **비합류**다. 기존 Maude 증인:

```text
cat(cons(cat(cons(a,nil),b),nil),nil)
  →* cat(cons(cons(a,b),nil),nil)
  →* cons(cons(a,b),nil)
```

두 후손은 기약이다. 그러므로 kind 회복 질의 성공을 이 계의 합류 YES로
표현하지 않는다. 이번 경계 입력은 정상 단계와 잘못된 sort 매칭 차단을 검사한다.

빈 sort S의 `f(Z:S)→a,b` 전체 frozen 입력은 44.112초에 NO를 받았다.
원시 출력은 `isS(varS(iz))→tt`의 유도와 조건이 feasible인
`<run(qa),run(qb)>`를 표시하고, 공통 후손이 불가능함을 판정했다.
이는 독립적인 보조 기호 peak가 아니라 원본 열린 항의 포크다.
전체 p 양성은 MAYBE, 전체 cat/cons 비합류 입력도 MAYBE였으므로 이 성공을
모든 열린 항이나 kind 번역으로 확대하지 않는다.

원본 열린 항 `p(Z:B)`는 타깃의 ground 코드 `run(qp(varB(iz)))` 또는 step 질의로
옮긴다. 원본 non-ground와 타깃 ground를 구분해야 한다. 두 변수 ID를 다르게
만든 음성 대조도 포함했다. 임의의 열린 항 전체에 대한 정리는 별도 의무다.

## 남은 증명 의무와 제품 구현 판단

일반 frozen 번역에 필요한 핵심은 원본 단계 모의만이 아니다.

1. 성공한 정적 술어가 원래 선언 기반 sort 및 kind와 동치이고, 보조 기호나
   서로 다른 ID를 적법한 원본 치환으로 받아들이지 않는다는 순수성 정리.
2. 유한 조건 유도와 문맥 step의 상호 귀납으로 step과 원본 한 단계가 대응함.
3. 순수 `run(Q(t))`에서 출발한 모든 타깃 경로가 다시 순수 run 코드이고,
   타깃의 공통 후손이 **원본의 공통 후손**으로 복호화됨.
4. 모든 유한 열린 원본 항을 서로 다른 typed variable ID로 주입하고,
   치환의 동일성 및 원본 변수의 sort 제한을 보존함.
5. 사용하지 않는 보조 규칙 제거는 추가 변수로 기호가 유입될 수 있음을
   고려한 별도 전제가 필요함. 이번 split 두 입력의 논증을 일반화하지 않음.
6. 과적재·다중 kind·서명 누락·AC/owise·다른 속성 등은 이번 작은 단일-kind
   예제의 지원 범위 밖임. 실제 P4 전체나 기존 제품 판정에 자동 적용하지 않음.

작은 성공과 일반 건전성 증명을 구분한다. 연구용 입력·스크립트·증거 외에는
수정하지 않았으며, 제품 구현은 사용자 지시를 기다린다.

## 증거·실행 규율·재현

- `.ari/.cops`: 실제 입력 쌍. `.source.json/.scope.json`: 원본 또는 제한.
- `*.request.json`, `*.html`, `*.txt`, `*.result.json`: 요청, 원시 응답,
  entity decoding 출력, 예산·KST 시작/끝·HTTP wall time·해시.
- `validation.json`: 별도 파서·해시·직렬 실행·기존 파일 보존 감사.
- 첫 두 응답 metadata의 UNPARSED는 초기 파서 상태다. 원시 응답을 보존하고
  `validation.json`의 audited_verdict에서 최상위 첫 줄 YES/NO를 정확히 읽었다.
  중간 infChecker/Prover9의 YES/NO를 최종 판정으로 읽지 않는다.
- MAYBE 5바이트만 반환된 요청은 입력 수용·명시적 timeout을 확인하지 못했다.
  wall time이 예산 부근이라는 이유로 TIMEOUT으로 재분류하지 않는다.
- 모든 제출은 직렬 120초다. 명시적 TIMEOUT일 때만 동일 입력 300초 재시도한다.
  재측정은 다른 파일명으로 보존하며 기존 TSV에 합치지 않는다.
- 서버 원시 출력의 시계는 그대로 보존하고, 연구 실행 시각은 KST로 기록한다.

```sh
TZ=Asia/Seoul python3 -B docs/research/2026-11-29-confident-ownweb-join/audit.py
TZ=Asia/Seoul python3 -B docs/research/2026-11-29-confident-ownweb-join/verify_fragments.py
```

`probe.py submit`은 외부 실행이다. 이미 저장된 요청이 있으면 덮어쓰지 않고
중단한다. 기존 411개 수정/미추적 파일은 시작 해시와 대조한다.
최종 감사에서 입력 31쌍의 규칙·서명·조건 동일성과 22회 직렬 실행을 확인했다.
별도 AProVE 작업은 읽기만 했고, 기본 체크아웃·기존 TSV·계획·제품 코드·
기존 증거는 보존한다. 새 작업트리, 커밋, push, merge, 실제 사양 외부 전송,
대형 스윕, 웹 CLI 통합, 로컬 배포 검색은 수행하지 않는다.
