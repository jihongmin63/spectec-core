# MFE의 비실행 조건 등식과 JOIN 합류성 판정

2026-11-28 KST, `feat/rewrite-sorted-confluence`의 미커밋 작업에서 재현했다.
**미바인딩 `=` 조건의 경고를 무시한 CRC 성공을 JOIN CTRS의 합류성
증명으로 받아들일 수 없다는 구체적인 반례를 확보했다.** 이것은 모든 기존
YES가 거짓이라는 주장이 아니다. 새 측정이나 기존 표의 승격에는 이 문제가
해결되었거나 해당 문제가 없다는 근거가 필요하다.

## 반례와 원본 의미

모든 상수와 변수는 같은 정렬 `V`다. 함수 기호는 모두 0항이다.

```text
b -> d if c ↓ Y
a -> p if b ↓ d
a -> q
```

JOIN의 반사성으로 `Y=c`를 고르면 첫 조건이 성립하므로 `b -> d`다.
따라서 두 번째 조건도 성립하고 `a -> p`, `a -> q`가 모두 가능하다.
`p`와 `q`를 좌변으로 하는 규칙이 없고 두 상수는 다르므로 서로 합류하지
않는다. 이 예는 **국소 합류성도 거짓**이다. 종료성 가정의 누락이나 타입
소거 때문에 생긴 반례가 아니다. 조건을 제외한 모든 축약도 `a` 또는 `b`를
제거하므로 유한하다.

실제 MFE 입력은 첫 조건을 `ceq b = d if c = Y .`로 인쇄한다. 현재
`To_mfe`가 출력하는 `=`와 같은 표현이다. 내장 BOOL은 끄고 CRC만 실행했다.

## 한 변수씩 바꾼 대조 실험

| 첫 규칙 | 미바인딩 경고 | CRC 원시 출력 | `p = q if b = d` 처리 |
|---|---|---|---|
| `ceq b = d if c = Y .` | 있음 | `locally-confluent` | `unfeasible` |
| `ceq b = d if Y := c .` | 없음 | 미해결 임계쌍 | `pending` |
| `eq b = d .` | 없음 | 미해결 임계쌍 | `pending` |
| 첫 규칙 제거 | 없음 | `locally-confluent` | `unfeasible` |

네 실행은 직렬이며 각각 약 1.0–1.2초였다. 이 수치는 작은 재현의 벽시계이며
P4 비용 추정치가 아니다. 도구는 Maude 3.5.1 / Full Maude 3.5.1a,
MFE 3.0 / CRC 3t다. 실행 시각, 바이너리·관련 Maude 소스의 SHA-256,
원시 입력과 출력은 [증거 디렉터리](2026-11-28-mfe-binder-evidence/)에 있다.

## CRC 안에서 일어나는 일

로컬 `src/CRChC/crchc3u.maude` 기준:

1. `crcCritPairs`(1031행)는 `getEqs(M)`를 순회한다. **Full MFE가 처음부터
   문제 규칙을 CP 생성에서 누락하는 것은 아니다.** 원시 `show all critical
   pairs` 출력에 그 규칙의 자기 중첩 `d = d if c = Y /\ c = #Y#`가 있다.
2. `confluenceCheck`(1197행)는 조건부 임계쌍을
   `crcContextJoinableAndUnfeasibleCPs`로 보낸다.
3. 이 함수(734행)는 `preunfeasible`을 먼저 호출한다.
   `preunfeasible`(769행)은 ground 조건 양쪽에서 `metaNormalize`와
   `metaReduce`의 결과가 각각 같고, 원래 두 항이 다르면 불가능으로 본다.
4. 핵심 Maude는 미바인딩 `=` 조건의 등식을 실행하지 않는다. 핵심 파서로
   같은 모듈을 넣고 `getEqs(upModule(...))`를 읽으면 `b = d if c = Y`가
   아예 빠져 있다. 이 관찰과 Full MFE의 메타 모듈 보유 여부를 구분해야 한다.
5. 결과적으로 `b`와 `d`가 서로 다른 기약항인 것처럼 취급되어, 실제 JOIN
   의미에서 가능한 `b ↓ d`가 `unfeasible`로 제거된다. Full MFE 원시 출력의
   상태와, 핵심 파서로 만든 모듈의 `preunfeasible(..., b = d) = true`를
   각각 기록했다. 핵심 파서 실험만으로 Full MFE의 원본 등식 누락을 주장하지
   않는다.

`Mfe.crc_verdict`는 `locally-confluent` 문자열을 `Yes`로 읽기 때문에 이
문제가 사용자 결과까지 전달될 수 있다. 일반적인 국소 합류성→합류성의
종료성 전제는 별도 문제이며, 이 반례는 이미 국소 합류성부터 거짓이다.

## 외부 JOIN 경로와 수정 경계

이 예의 모든 연산자 인자와 변수 정렬은 `Val`로 놓을 수 있어 기존 외부
exporter의 지원 범위다. `test_sorted_confluence.ml`에서 원본과 injection
결과 모두 `a`의 두 축약 `p`, `q` 및 두 항의 기약성을 확인했다. 이는 이
작은 증인의 보존 검사이며 일반 번역의 증명이나 실제 JOIN 도구 통합 검사가
아니다.

`=`를 일괄 `:=`로 바꾸는 수정은 하지 않는다. 일반 JOIN과 한쪽 방향 매칭은
같지 않기 때문이다. 외부 JOIN 경로의 미검증 도구 결과도 계속
`UNVERIFIED-TOOL-*`다. 사용자가 미바인딩 경고가 있는 YES 차단을 명시적으로 승인하여 기본 판정
수용 부분을 수정했다. `Mfe.result_of_output`이 공통 분류를 담당하고,
단일·배치 모두 경고가 있으면 CRC/ChC를 `ERROR`로 기록한다. 줄바꿈을
정규화하며 성공 문구 앞뒤의 경고를 모두 검사한다. 다른 일반 경고만으로
결과를 거부하지 않는다. 시간 초과한 배치 행은 기존대로 `TIMEOUT`이다.

이 수정은 잘못된 YES 기록을 차단하지만, 원본 규칙의 JOIN 의미를 MFE에서
제대로 검사하도록 고치는 해법은 아니다. `ERROR`는 비합류 판정이 아니다.
기존 `upgrade`는 `ERROR`를 정규화된 YES로 승격하지 않으므로 경고가 있는
기준 판정은 보수적으로 남는다. 기존 결과 TSV는 변경하지 않았고, 재개
드라이버는 이미 기록된 YES를 재검사하지 않으므로 기존 파일을 이어 쓰는
것만으로 이 수정을 적용한 재측정이 되지는 않는다.

회귀 검증에서 수정 전 실제 `Mfe.check`는 이 증인에 `YES / YES`를 반환하여
테스트가 실패했고, 수정 후 단일·배치 모두 `ERROR / ERROR`가 됐다. 같은
배치 뒤의 경고 없는 합류 입력은 `YES / YES`, 무조건 `b -> d` 대조군은
`MAYBE / YES`를 유지했다. 선택 실행 테스트는 다음과 같다.

```sh
TZ=Asia/Seoul opam exec --switch=spectecx -- dune exec \
  spectec/test/rewrite/mfe_integration.exe -- \
  /root/spectec-core/spectec/tools/maude/maude \
  /root/spectec-core/spectec/tools/mfe
```

## 재현

저장소 루트에서 설치된 도구 경로를 명시한다. 결과 디렉터리는 새 경로나
빈 디렉터리여야 한다. 스크립트는 네 경우를 직렬로 실행하고, 각 프로세스의
20초 제한과 출력 완료 표식을 사용한다. 설치된 도구는 수정하지 않는다.

```sh
TZ=Asia/Seoul python3 docs/research/2026-11-28-mfe-binder-probe.py \
  --maude /root/spectec-core/spectec/tools/maude/maude \
  --mfe-dir /root/spectec-core/spectec/tools/mfe \
  --out /tmp/mfe-binder-new-run
```

종료 코드 0은 **위 문제와 대조군이 재현되었다**는 뜻이다. 검증 대상의
합류성 성공이나 도구의 건전성을 뜻하지 않는다. 도구가 고쳐져 다른 결과가
나와도 스크립트는 불일치로 실패하므로 새 원시 출력을 검토해야 한다.
