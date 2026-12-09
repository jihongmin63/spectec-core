# meta2 외부 선언 및 confluence 검증 설계

## 목표

`kaist-plrg/p4-spectec`의 `meta2` 브랜치에 있는 `spec-meta/common`과
`spec-meta/{al,sl}` 명세를 현재 `spectec.rewrite` 파이프라인으로 읽고,
분석 CTRS를 생성한 뒤 MFE Church-Rosser Checker로 심볼별 합류성을 측정한다.

원본 명세는 `extern syntax json`, 외부 관계 3개, `rulegroup` 56개를 사용한다.
현재 `new-rewrite` 프런트엔드는 이 세 구문을 지원하지 않는다. 이번 변경은
이 명세를 분석하는 데 필요한 호환성만 추가한다.

## 선택한 접근

외부 타입과 외부 관계는 EL과 IL에 독립된 선언으로 보존한다. 외부 관계는
타입이 있는 결정적 자유 연산자로 CTRS 서명에 들어가지만 정의 규칙은 갖지
않는다. `rulegroup`은 EL에서 구문과 그룹 제약을 검사한 뒤 기존 IL의 평평한
규칙 목록으로 내린다.

명세 파일을 현재 문법으로 임시 변환하는 방법은 원본과 다른 입력을 검사하게
되므로 사용하지 않는다. 최신 p4-spectec 프런트엔드 전체를 이식하는 방법도
rewrite 라이브러리의 분석 목표에 필요하지 않은 실행기·SL 변경까지 끌어오므로
사용하지 않는다.

## 외부 타입

파서는 `extern syntax T`를 EL `ExternSynD`로 만든다. elaborator는 이름 중복과
타입 식별자 유효성을 기존 타입 선언과 같은 방식으로 검사하고,
`Ctx.Typdef.Extern`으로 등록한 뒤 IL `ExternTypD`를 방출한다. 따라서 이후의
`VarT T`는 정상적으로 타입 검사되며 일반 forward declaration과 구분된다.

CTRS에는 외부 타입의 생성자나 판별 규칙을 만들지 않는다. Maude sort 복구에서는
외부 타입을 `Val`로 넓힌다. 외부 값의 폐쇄된 생성자 집합을 알 수 없는 상황에서
별도의 비어 있는 sort를 선언하면 임계쌍을 부당하게 제거할 수 있기 때문이다.
`Val` 사용은 더 많은 well-sorted 항과 겹침을 허용하므로 합류성 판정에 보수적이다.

외부 값을 실제로 실행하기 위한 `ExternV`, JSON codec, runtime callback은 추가하지
않는다. 현재 메타 명세의 합류성 분석에서는 `json` 값이 변수와 `EXT json`
생성자의 인자로만 나타난다.

## 외부 관계

파서는 `extern relation R: ...`를 EL `ExternRelD`로 만들고 input hint를 일반
관계와 같은 방식으로 elaboration한다. 관계 context는 `Extern`과 `Defined`를
구분하되, 둘의 서명 조회는 동일하게 동작한다. 외부 관계에는 규칙 추가를
허용하지 않는다. IL에는 `ExternRelD { relid; reltyp }`를 남긴다.

`To_ctrs`는 외부 관계의 rewrite rule과 slice root를 만들지 않는다.
`Spec_index`와 `Maude_sorts`는 입력 sort와 결과 sort를 복구해 외부 관계 호출을
정상적인 Maude operator로 선언한다. 이 연산자는 규칙 없는 자유 함수로 취급한다.
검증 결과는 이 결정적·불투명 외부 연산자 모델에 대한 판정이며, 임의의 외부
구현 자체의 합류성을 증명하지 않는다.

## rulegroup 호환성

EL에 `RuleGroupD`를 추가하고 다음 구문을 읽는다.

```text
rulegroup R/group {
  rule R/a: ...
  rule R/b: ...
}
```

elaborator는 각 내부 rule의 관계 이름이 그룹의 관계 이름과 같은지 검사하고,
기존 `elab_rule_def`를 source order대로 호출한다. ordinary group은 기존 flat IL
규칙과 의미가 같다. `otherwise` 규칙은 upstream 제약과 같이 다른 규칙과 같은
group 안에 둘 수 없고, 여러 개도 허용하지 않는다. 현재 meta2의 56개 group은
ordinary group이므로 이 lowering이 정보를 잃지 않는다.

그룹 이름은 진단과 EL 출력에는 보존하지만 CTRS에는 영향을 주지 않는다. 현재
rewrite IL과 Maude surface가 규칙 그룹을 소비하지 않기 때문이다.

## 오류 처리

외부 타입·관계의 중복 이름은 기존 정의와 같은 위치 포함 진단을 낸다. 외부
관계에 `rule`을 붙이거나, rulegroup 안에서 관계 이름이 다르거나, 금지된
`otherwise` 조합을 쓰면 elaboration 오류로 중단한다. 지원하지 않는 외부 함수
선언은 지금처럼 parse 오류로 남긴다.

## 테스트와 검증

TDD 순서는 다음과 같다.

1. `extern syntax`, `extern relation`, `rulegroup`을 함께 쓰는 작은 명세를 추가하고
   parse/elaboration/analysis module 생성이 실패하는 것을 확인한다.
2. 구문과 EL/IL 선언을 구현해 작은 명세가 통과하게 한다.
3. 외부 관계 operator가 Maude 서명에는 있고 CTRS 정의 head와 slice root에는
   없는지 검사한다.
4. 잘못된 group 관계 이름과 외부 관계 rule을 거부하는 음성 테스트를 추가한다.
5. `test/rewrite`, 관련 elaboration 테스트, `bin/main.exe` 빌드와 impty CTRS golden을
   실행한다.
6. 원본 meta2의 `common+al`, `common+sl` 각각에 대해 `--list-symbols --sizes`와
   analysis module 생성을 확인한다.
7. 별도 TSV에서 심볼별 CRC를 직렬 실행한다. 우선 plain 60초, non-YES에 plain
   300초, 남은 non-YES에 `--crc-normalize --timeout 300`을 적용한다. 기존 TSV를
   재사용하거나 부분 측정값을 기존 컬럼에 합치지 않는다.

`YES`만 합류성 증명으로 보고한다. `MAYBE`, `TIMEOUT`, checker `ERROR`는 결함이
아니라 미증명으로 분류하며, 실제 결함 주장은 feasible non-joinable critical-pair
증인이 있을 때만 한다. 모든 로그와 실행 시각은 KST로 기록한다.

## 작업 격리와 산출물

구현은 `/root/spectec-core/.worktrees/extern-meta-confluence`의
`feat/extern-meta-confluence` 브랜치에서만 수행한다. 원본 meta2 checkout과 측정
TSV·로그는 `_test` 아래에 두어 제품 소스와 분리한다. 사용자 지시에 따라 커밋
시점이 정해질 때까지 변경은 미커밋으로 유지한다.
