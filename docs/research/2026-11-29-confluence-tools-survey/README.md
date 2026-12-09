# 장시간 합류성 검사와 sorted 지원 도구 조사

조사일: 2026-11-29 KST. 작업트리 `feat/rewrite-sorted-confluence`, HEAD `2b913d6c032afd066f09c42a76ef9a21396b4b58`.

## 결론

가장 구체적인 새 경로는 **CONFident 자체 웹의 최대 300초 예산**과 **최근 구현된 GTRS/Horn 절 입력**이다. 전자는 기존 ARIWeb 시간 제한을 피할 공식 실행 경로이고, 후자는 정적 sort 판정을 축약 가능한 항으로 만들지 않고 표현할 연구 경로다. 둘 다 이번 조사에서는 입력 실행을 검증하지 않았다.

Maude식 **subsort + kind + 일반 JOIN + 비ground**를 모두 직접 지원하고, 현재의 좁은 바인더 반례까지 통과한 대체 검사기는 이번 조사에서 확인하지 못했다. MFE/CRC가 가장 직접적인 order-sorted 검사기지만, 이미 확인된 미바인딩 조건 문제는 시간 예산으로 해결되지 않는다. `ERROR` 차단과 `UNVERIFIED-TOOL` 정책은 유지한다.

## 무엇을 확인했는가

- 공식 웹 폼, 도구 설명, 공개 사용법, 논문과 저자 벤치마크를 조사했다. 설치, 새 합류성 실행, 실제 사양 전송은 하지 않았다.
- 이전 합성 입력 실험과 이번 문헌상의 결과를 구분한다. 아래 시간 옵션은 문서/현재 폼에서 확인한 값이며 장시간 실측 결과가 아니다.
- 기본 체크아웃의 별도 AProVE 1800초 작업이 실행 중임을 읽기 전용으로 재확인했다. 그 프로세스와 산출물은 건드리지 않았다.
- 원문 스냅샷과 GET 시각·응답·SHA-256은 이 디렉터리의 `fetch-results*.json`에 있다. 조회 실패도 기록했다.

## 도구 비교

| 도구/계열 | 실제 대상과 sort 의미 | 일반 JOIN / 비ground | 긴 실행·입수 경로 | 이번 문제에서의 판단 |
|---|---|---|---|---|
| **MFE / CRC** | Maude conditional order-sorted equational specification; subsort를 직접 사용 | 일반 조건식을 취급하나 기존 미바인딩 경고 반례로 전체 지원을 인정할 수 없음. ground 전용 도구는 아님 | 이미 로컬 설치. 현재 래퍼 `--timeout` 가변 | 현재 의미에 가장 가까움. 유효한 입력의 TIMEOUT 재시도용 |
| **CONFident 자체 웹** | JOIN/oriented/semi-equational CTRS, 최근 GTRS+Horn | 일반 JOIN 대상. GTRS도 ground 전용은 아니지만 sorted 열린 항의 번역은 별도 문제 | 현재 폼 1–300초, 기본 120초. 현재 페이지에서 로컬 배포본은 확인 못함 | **첫 후속 실험 우선순위** |
| **CO3** | JOIN CTRS를 포함한 조건부 시스템; 변환 후 충분조건 검사 | JOIN 지원. native order-sorted 지원은 확인 못함 | 공식 페이지는 ARIWeb 경로. 로컬 배포본 미확보 | 빠른 MAYBE라면 시간만 늘릴 효과는 불확실 |
| **crest** | ARI LCTRS, 명시적 many-sorted signature와 SMT 제약 | SMT guard는 rewrite JOIN이 아님. 일반항을 다루지만 모든 변수 치환이 자유로운 CTRS와는 다름 | Linux 바이너리·소스 공개, `-t/--timeout`, `--seq` 확인 | 산술/타입 보존 부분계에는 유용. 전체 대체는 아님 |
| **CRaris** | ARI LCTRS; SMT 이론과 many-sorted terms | 일반 JOIN CTRS 직접 입력 경로는 확인 못함 | OCaml bytecode 공개, SMT solver 필요. 로컬 시간 옵션 미확인 | crest와 같은 의미 차이 |
| **ACP** | TRS와 oriented CTRS | 일반 JOIN을 그대로 넣는 대체 경로로 확인 못함 | 공식 서버에 소스 archive 0.60–0.74 공개 | oriented로 바꾸면 안 되는 이번 문제의 직접 후보 아님 |
| **ConCon** | oriented first-order CTRS; 결정성 등 기준과 인증 지원 | 일반 JOIN 직접 지원 아님. 비ground CTRS 기준 있음 | 과거 공개 배포 문헌 있음. 현재 공식 URL은 404 | 역사적 대조군. 획득·빌드 검증 안 됨 |
| **CSI** | first-order TRS. order-sorted decomposition은 증명 기법 | 일반 JOIN CTRS 직접 지원 아님 | 공식 페이지 Linux 바이너리·소스 안내, CLI 시간 인자 문헌 있음 | 건전한 TRS 번역이 확보된 다음 후보 |
| **Hakusan / Saigawa / CoLL** | first-order TRS 합류성 | 일반 JOIN/sort 선언의 직접 수용 확인 못함 | 공식 공개 배포. Hakusan 0.13은 2026-06-27 릴리스 | 동일하게 TRS 번역이 먼저 필요 |
| **CafeOBJ / CITP** | native order-sorted 대수 명세, 귀납 증명·critical pair 기능 | Bool 조건식/증명 환경을 일반 JOIN 바인더 검사기로 볼 수 없음 | 공식 구현·매뉴얼 존재 | 독립 자동 합류성 검사기 대체로 확인 못함 |
| **Agda rewriting** | 의존 타입을 가진 rewrite rule의 confluence 검사 | 잘 타입된 패턴 규칙의 조건. 이번 extra-variable JOIN·kind 의미와 다름 | 로컬 `--confluence-check` | typed라는 이유만으로 대체할 수 없음 |

근거: [CRC 공식 설명](https://maude.lcc.uma.es/CRChC/), [CONFident 공식 폼](http://zenon.dsic.upv.es/confident/), [CO3 2026 설명](https://project-coco.uibk.ac.at/2026/participants/papers/CO3.pdf), [crest](https://jonas.schoepf.me/crest/index.html), [CRaris](https://www.lctrs.jp/tools/craris/), [ACP archive](https://www.nue.ie.niigata-u.ac.jp/tools/acp/), [ConCon 1.5 설명](https://project-coco.uibk.ac.at/2017/papers/concon.pdf), [CSI](https://cl-informatik.uibk.ac.at/software/csi), [Hakusan 등](https://www.jaist.ac.jp/project/saigawa/), [CafeOBJ 매뉴얼](https://cafeobj.org/files/reference-manual.html), [Agda 매뉴얼](https://agda.readthedocs.io/en/stable/language/rewriting.html).

## 긴 예산을 실제로 설정할 경로

### CONFident 자체 서비스: 최대 300초

현재 [공식 웹](http://zenon.dsic.upv.es/confident/)의 `txtTimeout`은 1–300초, 기본값 120이다. COPS 텍스트를 받는다. ARI 파일을 그대로 보낸다는 뜻은 아니다. 폼의 `CONFident v1.0` 표기만으로 서버의 정확한 실행 버전을 특정할 수 없다.

[2024 논문 §8](https://fi.episciences.org/14128/pdf)은 60초에서 증명하지 못한 COPS 311, 312, 353, 524, 1138을 120초에서는 증명했다고 보고한다. 따라서 예산 확대가 도움이 되는 실례는 있다. 우리 입력에도 그렇다는 증거는 아니다. 같은 논문은 여러 processor의 개별 시간 제한도 설명하므로, 외부 deadline만 늘리는 것과 탐색 자체를 늘리는 것은 구분해야 한다.

현재 [저자 벤치마크 페이지](http://zenon.dsic.upv.es/confident/benchmarks.html)에는 120초 GTRS 결과 링크도 있다. 이것은 이번 세션의 실행 결과가 아니다.

[ARIWeb](https://ari-web.uibk.ac.at/)의 현재 폼은 최대 60초이고, CTRS CO3/CONFident는 2025 도구 라벨이다. 2026 논문의 기능을 이 배포에 자동으로 귀속하면 안 된다. [CoCo 2026](https://project-coco.uibk.ac.at/2026/)의 60초도 대회 실행 제한이지 모든 검사기의 내재 한계는 아니다. 대회 패키징 지침만으로 공개 다운로드 가능성을 주장할 수 없다.

### MFE: 현재 래퍼의 검사 예산 확대

현재 작업트리 `spectec/lib/rewrite/mfe.ml`의 `run_mfe`는 로딩과 검사 예산을 구분한다. `check`/`check_batch` 기본 60초는 인자로 바꿀 수 있고, `spectec/lib/cli/rewrite/confluence_command.ml`에서 `--timeout`을 전달한다. 따라서 유효한 입력에 600초 등 더 긴 예산을 주는 데 새 checker 구현은 필요 없다. 이번에는 실행하지 않았다.

CRC는 종료성을 전제로 하는 검사이며, 오래된 공식 매뉴얼에는 membership axioms, built-ins, `owise` 제한도 명시되어 있다. 현재의 미바인딩 조건 `ERROR`를 없애서 장시간 실행하는 것은 유효한 우회가 아니다. [CRC 매뉴얼](https://maude.lcc.uma.es/CRChC/files/crc3.pdf).

### crest: 공개 로컬 배포와 명시적 timeout

[공식 사용법](https://jonas.schoepf.me/crest/sources/crest-cr-usage.txt)에 `crest-cr FILEPATH -t TIMEOUT --seq`와 `--ari`가 있다. `--ari`는 fully sorted ARI 출력을 제공한다. Linux 바이너리와 소스 배포 링크, Z3 의존성도 확인했다. 설치·실행은 하지 않았다.

홈페이지의 버전 제목은 1.0.0.7인데 현재 usage 파일은 1.0.0.8이다. 후속 실행에서는 실제 binary hash/version을 기록해야 한다. `--wcr`는 local confluence이며 종료성을 증명하지 않는다고 사용법에 명시되어 있다.

다만 [ARI LCTRS 문법](https://project-coco.uibk.ac.at/ARI/lctrs.php)의 sort는 many-sorted이며 guard는 SMT 이론식이다. `b ↓ x:A`를 SMT equality로 바꾸면 요구한 의미가 보존되지 않는다. subsort injection과 kind 복구가 필요한 전체 번역의 성공 사례로 볼 수 없다.

## 가장 관련성 높은 새 연구: Horn 술어를 가진 GTRS

[IWC 2026 CONFident 논문, 인쇄 쪽 50–56](https://iwc2026.github.io/documents/iwc2026_proceedings.pdf#page=55)은 `HORN-CLAUSES` 파서와 원자 술어 조건을 구현했다고 설명한다. 웹 폼에도 같은 문법의 GTRS 예제가 있다. 논문은 문헌의 24개 GTRS 중 합류 15개·비합류 4개를 판정했다고 보고하며, Maude용 후속 확장은 아직 과제로 둔다.

이 지원은 “검사기에 정적 타입 기능을 새로 추가하자”는 제안과 다르다. 이미 존재하는 Horn 입력으로 원본의 선언 기반 타입 판정을 표현할 수 있는지 연구할 수 있다. 예를 들어 `A(c)`와 `Val(x) ⇐ A(x)`는 논리적 술어이며, `is_A(a) →* tt`처럼 술어 인자의 원본 축약을 자동 허용하는 규칙일 필요가 없다. 이 차이가 기존 split-witness 반례를 피할 가능성을 준다. 이는 **후속 연구 가설**이며 실제 합류성 양성·음성 대조를 통과한 번역이 아니다.

특히 `A(c)` 등의 ground Horn 사실만으로는 열린 `Z:A`에 대한 `A(Z)`가 따라오지 않는다. 따라서 `p(Z:B)→Z` 보존, 반복 변수, 잘못된 보조 기호 대입, kind 중간항, 바깥/안쪽 분기와 JOIN 반영성은 모두 남아 있다. frozen AST에서 겪었던 비ground 문제를 여기서 생략하면 안 된다.

## Maude→EGTRS 2026 논문: 직접 관련되지만 일반 해답은 아님

Salvador Lucas, [Maude Specifications as Equational Generalized Term Rewriting Systems: Functional Modules](https://hdl.handle.net/11705/PROLE/2026/10), PROLE 2026. 공식 저장소에서 원문 `maude-egtrs-2026.pdf`를 확보했다.

논문은 sort/subsort를 Horn 술어로, 일반 equality 조건을 JOIN으로 표현한다. 공리 집합이 비어 있으면 GTRS로 다룰 수 있다고 설명한다. 그러나 결론 §7은 번역의 정확성·완전성 증명과 의미 보존 조건의 확립을 후속 과제로 남긴다. 따라서 일반 건전성 정리가 확보된 번역으로 인용할 수 없다.

특히 §5.2 항목 3의 다음 절은 이번 원본 의미와 충돌한다.

```text
P_S(x) ⇐ x → y, P_S(y)
```

**우리 반례에 대한 분석:** `A(c)`와 `a→c`로 `A(a)`를 도출한다. 이어서 `x=a`이면 `b↓a`는 `a→b`로 만족한다. 따라서 `b→c if A(x), b↓x`가 허용되어 원래의 비합류를 가릴 수 있다. 이는 앞선 membership 가드 실패와 같은 결론이다. 논문의 예제 성공을 우리의 선언 기반 바인더 의미에 적용할 수 없다는 이유이며, 해당 논문 자체의 모든 의미론을 반박한다는 주장은 아니다.

이 절을 제거한 다른 번역은 별도 연구 대상이다. 제거만으로 열린 변수와 kind 의미가 해결됐다고 주장할 수 없다.

## ground로 범위를 줄일 때의 별도 자료

[Durán–Meseguer–Rocha, Ground confluence of order-sorted conditional specifications modulo axioms, 2020](https://experts.illinois.edu/en/publications/ground-confluence-of-order-sorted-conditional-specifications-modu/)는 귀납적 joinability와 계층적 방법을 연구한다. native order-sorted 조건부 명세와 직접 관련되지만, 결과는 ground이며 operational termination 등의 전제가 있다. 현재 요구하는 비ground 합류성의 대체가 아니다.

CafeOBJ의 정렬 언어·귀납 증명 기능도 자동 일반 JOIN 합류성 판정과 구분한다. Agda의 typed rewriting도 다른 규칙 형식이다. Maude의 SCC는 합류성을 가정하여 sufficient completeness를 검사하므로 합류성 검사 대체가 아니다. [SCC 공식 설명](https://maude.cs.illinois.edu/tools/scc/).

## 권장 후속 순서 — 이번에 실행하지 않음

1. **CONFident 자체 웹의 버전·입력 수용 확인과 120초 소규모 대조.** 기존 합성 양성/음성을 같은 JOIN 의미의 COPS 입력으로 준비하고, 하나씩 실행한다. TIMEOUT일 때만 동일 입력을 300초로 확대한다. 기존 ARIWeb5초 결과와 서비스/버전을 구분한다.
2. **GTRS 정적 Horn 타입 판정의 최소 대조.** split-witness 반례, 좁은 바인더의 후속 JOIN/RHS, 반복 변수와 `p(Z:B)→Z`를 먼저 확인한다. 이 연구에서 복잡한 AST interpreter를 바로 만들지 않는다.
3. **MFE는 허용된 입력의 실제 TIMEOUT만 예산 확대.** 미바인딩 조건 오류나 충분조건 부적용으로 빨리 나온 MAYBE를 긴 실행과 혼동하지 않는다.
4. **crest/CRaris는 의미가 맞는 부분계에 한정.** 전체 spec의 sort/kind/JOIN 번역이 해결됐다는 주장에 사용하지 않는다. CSI/Hakusan/ACP/ConCon도 각 입력 의미에 맞는 번역 증명이 먼저 필요하다.

성공 판정은 계속 “실제 입력 수용 + 작은 양성·음성 기대 결과 + 원본 비합류를 새 JOIN으로 숨기지 않는 검토”를 요구한다. 이번 조사는 그 성공 판정을 새로 통과한 후보를 보고하는 작업이 아니다.
