# 재작성 표현 비교 실험 계획

작성일: 2026-09-30 (KST)

## 목적과 범위

동일한 SpecTec 명세를 분석할 때 조건, 등치, 재귀 인자 전달의 표현이
합류성·종료성 자동 증명의 범위와 비용에 미치는 영향을 측정한다.
개발 과정의 시행착오를 비교 대상으로 삼지 않고, 최신 구현을 공통 기반으로
설계 선택 하나만 바꾼다. 기본 동작과 기존 측정 바이너리는 유지한다.

대상은 우선 `spectec/specs/p4`의 모든 정의와 의존 슬라이스다.
`impty/base`는 실행 준비 확인용이다. 정의 수와 고유 슬라이스 수를 구분하고,
같은 의존 슬라이스를 공유하는 정의들을 독립적인 표본으로 해석하지 않는다.
지원 범위 밖인 변환은 `NOT_APPLICABLE`로 남기며 실패 또는 성공에 포함하지 않는다.

## 연구 질문

1. 조건과 바인더의 정규화가 합류성 증명 범위와 비용에 어떤 영향을 주는가?
2. 조건을 펼칠 때의 인자 전달 방식이 종료성 증명에 어떤 영향을 주는가?
3. 타입별 등치의 규칙 구성이 분석 크기와 증명 범위에 어떤 영향을 주는가?

정당성의 적용 조건은 비교의 전제다. 일반 TRS의 증명, 정수 모델의 증명,
길이 모델의 증명을 구분한다. `TIMEOUT`과 `MAYBE`는 미증명이다.
과대근사한 TRS의 `NO`를 원명세의 비종료 증거로 해석하지 않는다.

예상은 다음과 같으며, 실험 결과로 확인해야 한다. 조건 표현은 서로 다른 슬라이스의
증명을 도울 수 있다. 같은 계산을 구현하는 인자 전달 방식도 종료성 처리기가 찾는
감소 관계에 영향을 줄 수 있다. 등치 규칙 수를 줄여도 보조 연산의 의존성이 늘면
전체 증명 비용은 줄지 않을 수 있다.

현재 실행 중인 interpreter–Native–Structural 결과값 비교는 실행 의미의 일치를
유한한 프로그램 집합에서 검사한다. 이 계획의 C/T/E는 그와 다른 분석 표현의
자동 증명 가능성을 측정한다. C의 YES는 해당 분석 CTRS의 합류성 판정이고,
T의 YES는 펼쳐진 TRS의 종료성 판정이다. 원명세에 관한 결론에는 번역·변환의
정당성 전제가 별도로 필요하다. 기존 실행 결과와 새 증명 결과는 연결하되 합산하지 않는다.

## 실험 행렬

| 실험 | 구성 | 변경하는 요소 | 고정하는 요소 |
|---|---|---|---|
| C: 합류성 | base, inline, unravel, unravel-bare, rebind | CRC 정규화 전략 | 명세, 타입별 등치, 스칼라 표현, 검사기, 예산 |
| T: 종료성 | flat, wrapped | 보조 규칙의 인자 전달 | 같은 분석 CTRS, 일반 TRS, 단일 AProVE 호출 |
| E: 등치 | adaptive, pairwise | 타입별 등치의 생성자 분기 | 타입 특수화, 다른 번역 패스, 검사 방식 |
| M: 보조 모델 | plain, integer, lengths | 산술·리스트 모델 | 명세, 예산, 자동 재시도 없음 |

### C: 합류성 정규화

- `base`: 현재 기본 분석 표현. 기본 패턴 접기·조건 정렬·otherwise 명시화를 포함한다.
- `inline`: 추가 바인더 인라인만 적용한다.
- `unravel`: 인라인 후 함수 호출 조건을 펼친다.
- `unravel-bare`: 단순 변수 바인더까지 펼친다.
- `rebind`: 계산 가능성 가드를 바인더로 복원한 뒤 펼친다.
- 펼치기를 포함하는 전략은 기존 약한 좌선형성 게이트를 통과한 슬라이스에만 적용한다.
- 고정 전략은 기본 검사나 다른 전략의 결과와 무관하게 독립 실행한다.
- 기본 `--crc-normalize` 재시도 사다리는 별도의 복합 전략이다. 독립 전략의
  성공 집합을 먼저 측정하고, 결합 효과는 동일한 총시간 예산에서 후속 평가한다.

### T: 종료성 인자 전달

- `flat`: 현재처럼 좌변 변수와 앞 조건이 묶은 변수를 개별 인자로 전달한다.
- `wrapped`: 원래 좌변의 인자 목록을 새 비활성 생성자로 감싸 전달하고,
  앞 조건이 새로 묶은 변수는 계속 전달한다. 좌변 전체의 정의된 호출을 감싸지 않는다.
- 두 구성 모두 `--no-child-split --no-integer-retry`로 다른 검사 경로를 끈다.
- 기본 예산 사다리도 끄기 위해 `--budget`과 `--budget-from`을 같은 값으로 둔다.
- 동일한 원명세 슬라이스를 비교한다. 인코딩별 의존 쌍 분해가 달라질 수 있으므로
  자식 번호가 같다는 이유로 같은 문제라고 가정하지 않는다.

### E: 타입별 등치

- `adaptive`: 현재 기본값. 생성자가 4개 미만이면 쌍 열거, 그 이상이면 번호 분기.
- `pairwise`: 모든 variant 타입에서 생성자 쌍을 열거한다.
- 타입별 등치 특수화와 단형화는 두 구성 모두 유지한다.
- 생성자가 n개인 타입의 해당 등치 규칙은 쌍 열거에서 n²개,
  번호 분기에서 2n+2개다. 보조 산술의 의존 규칙까지 포함한 전체 슬라이스 크기도 잰다.
- 우선 기본 합류성 및 flat 일반 TRS에서 비교한다. 타입 특수화 자체의 효과는
  이 실험의 결론에 포함하지 않는다.

### M: 정수 및 길이 모델

각 모델을 독립적으로 실행하여 적용 범위와 성공 집합을 비교한다.
plain에서 성공한 대상도 다른 모델의 적용 여부를 기록한다.
정수·길이 모델의 YES는 원명세 증명 수에 더하지 않는다.
이 실험은 주 실험 C/T/E를 보완하는 탐색이며 모델 정당화 정리를 대신하지 않는다.

## 측정 프로토콜

1. 명세 파일 목록, 바이너리, 소스 상태, 도구 파일, 실험 설정을 해시와 함께 고정한다.
2. 결과는 저장소 밖의 새 디렉터리에 저장한다. 기존 표를 덮어쓰거나 서로 다른
   예산의 부분 재측정을 한 컬럼에 합치지 않는다.
3. 심볼마다 새 프로세스로 하나씩 직렬 실행한다. 다른 무거운 측정이 실행 중이면
   시작하지 않는다. 현재 `rewrite-clean-20260930`의 본 측정과 timeout 재측정이
   모두 끝난 뒤 실행한다.
4. 각 구성은 같은 대상 목록을 사용한다. 재개는 입력·도구·설정이 동일할 때만 허용한다.
5. 1차 예산은 CRC 60초, AProVE 20초로 둔다. 300초 비교가 필요하면 전체 대상에 대해
   새 실행 디렉터리에서 별도 실험한다. timeout만의 후속 조사는 별도 cohort로 명시한다.
6. 외부 프로세스 제한과 도구 내부 증명 예산을 함께 기록한다. 예산에 걸린 실행 시간을
   증명에 필요한 시간으로 해석하지 않는다.
7. 결과값 대조는 구현 검증 자료다. 유한한 테스트 일치를 의미 보존의 증명으로 쓰지 않는다.

전수 실행 전에는 별도 출력 디렉터리에서 impty 준비 검증과 P4의 소·중·대 슬라이스
몇 개를 먼저 실행해 입력 생성 비용과 외부 제한이 적절한지 확인한다.
이 준비 표본은 전수 결과에 합치지 않는다. 주 실험은 심볼당 CRC 7회와 AProVE 4회를
실행하므로, 모두 제한 시간을 소진하면 내부 검사 예산만 `N × 500초`다.
예를 들어 N=650이면 약 90.3시간이며 번역·입력 생성 시간은 별도다.
이는 완료 시각 예측이 아니라 예산 규모다. 실제 N과 준비 측정 시간으로 실행 규모를 확정한다.

## 수집할 자료

- 구성·원명세 심볼·보장 범위·적용 여부·판정
- 실제 전체 경과 시간, 도구 보고 시간, 제한 시간
- 검사 전 규칙/조건 수, 검사 입력의 해시와 바이트 수
- 명령행, stdout/stderr, 실행 시각(KST), 바이너리·명세·도구 해시
- 구성별 성공 집합, 공통 성공 집합, 한 구성만 성공한 집합

주 지표는 증명된 대상 수와 전체 소요 시간이다. 시간 비교는 공통 성공 대상과
전체 대상의 비용을 함께 제시한다. 임계쌍 수와 증명 처리기 정보는 도구가 제공할 때
보조 자료로 수집하며, 출력에서 확인하지 못한 값을 추정해 채우지 않는다.

`unique_input_hashes`는 생성된 입력 파일의 중복 수를 확인하는 지표이며,
이름만 다른 동형 슬라이스까지 식별하는 값은 아니다. 표에는 정의별 판정 수와
입력 해시별 고유 수를 함께 적는다. 비용 차이가 작으면 실행 순서·시스템 부하의
영향을 확인하기 위해 별도 디렉터리에서 같은 전체 실험을 반복한다.

## 구현과 검증 순서

1. 기본값을 유지하는 등치·인자 전달 옵션을 라이브러리와 CLI에 추가한다.
2. 합류성 고정 전략 실행을 추가하고 적용 불가능한 변환의 실행을 막는다.
3. 직렬 실험 드라이버에 실행 계획 출력, 새 결과 디렉터리, 해시 검증 재개,
   판정별·보장 범위별 집계와 외부 제한 시간을 구현한다.
4. 다중 조건의 변수 전달, 두 등치 방식의 구체적 계산 결과, WLL 게이트,
   옵션 충돌, 드라이버의 재개·timeout·결과 파싱을 검증한다.
5. 기존 단위·CLI 회귀 테스트와 기본 출력 비교를 수행한다.
6. 실제 전수 실험은 기존 측정 종료 후 tmux에서 직렬 수행한다.

## 실행 인터페이스

코드 위치는 `experiment/rewrite-encodings` 브랜치의 별도 worktree다.
기존 `new-rewrite`, `cleanup/rewrite`와 측정용 바이너리는 유지한다.
드라이버는 Linux의 프로세스 관리 기능과 Python 표준 라이브러리를 사용한다.

| 직접 사용할 CLI 옵션 | 용도 |
|---|---|
| `confluence --crc-strategy base\|inline\|unravel\|unravel-bare\|rebind` | 재시도 없이 정규화 전략 하나 검사 |
| `confluence --emit --crc-strategy MODE --symbol NAME` | 같은 고정 전략의 검사 입력만 출력 |
| `termination --unravel-carry flat\|wrapped` | 일반 TRS의 전달 방식 선택; wrapped는 두 자동 재시도 옵션을 꺼야 함 |
| `--equality-encoding adaptive\|pairwise` | `rewrite`, `run`, `confluence`, `termination`의 등치 구성 선택 |

### 빌드와 계획 생성

아래 명령은 저장소 최상위에서 실행한다. 도구는 기존 설치를 읽기만 하며,
`plan`은 심볼 목록을 번역해 실행 목록과 manifest를 저장한다. 검사기는 호출하지 않는다.

```bash
cd /root/spectec-core/.worktrees/rewrite-experiments
export TZ=Asia/Seoul
opam exec --switch=spectecx -- dune build --root spectec -j 1 bin/main.exe

experiment_args=(
  --repo "$PWD"
  --exe "$PWD/spectec/_build/default/bin/main.exe"
  --spec "$PWD/spectec/specs/p4"
  --out /root/spectec-rewrite-encoding-experiments-20260930
  --maude-bin /root/spectec-core/spectec/tools/maude/maude
  --mfe-dir /root/spectec-core/spectec/tools/mfe
  --aprove-bin /root/spectec-core/spectec/tools/aprove/runme
  --group crc --group carry --group equality
  --crc-budget 60 --term-budget 20 --outer-timeout 300
  --wait-for-baseline-dir /root/spectec-rewrite-cleanup-20260930
)
python3 spectec/experiments/rewrite/run.py plan "${experiment_args[@]}"
```

주 실험은 심볼마다 C의 5개 구성, T의 2개 구성, E의 4개 구성을 실행한다.
`--group models`를 추가하면 M의 3개 구성도 실행한다.
`--group`을 생략하면 네 그룹 모두 실행한다.
대상을 줄이려면 `--symbol '$join_text'` 등을 반복 지정한다.

### tmux에서 직렬 실행

먼저 `tmux new-session -s rewrite-encoding-experiments`로 세션을 만들고,
그 셸에서 위의 `cd`, `export`, `experiment_args` 정의를 수행한 뒤 실행한다.
이미 `plan`을 저장했으므로 `--resume`이 필요하다.

```bash
python3 spectec/experiments/rewrite/run.py run "${experiment_args[@]}" --resume
```

`--wait-for-baseline-dir`는 기존 본 측정과 timeout 재측정이 모두 정상 종료할 때까지
기다린다. 생략해도 현재의 기존 측정 디렉터리가 있으면 감지하고, 미완료라면 실행을 거부한다.
새 드라이버 간 동시 실행은 공통 잠금으로 막는다. 외부에서 수동 실행한 임의의 검사기까지
감지하지는 않으므로 다른 무거운 실험을 동시에 시작하지 않는다.

### 재개·예산 변경·집계

- 중단한 실행은 **동일한 인자와 `--resume`**으로 재개한다. 완료된 원자적 기록만 건너뛴다.
- 바이너리·명세·도구·드라이버·tracked 소스 diff·설정이 달라지면 재개를 거부한다.
  소스 식별은 HEAD와 diff 해시, 실제 실행 식별은 바이너리 해시를 사용한다.
- 논문용 본 실행은 검토한 코드를 커밋한 후 새 계획을 생성하고, 해당 커밋과
  `manifest.json`을 함께 보관한다. 해시만으로 사라진 소스 내용을 복구할 수는 없다.
- 300초 비교는 `--crc-budget 300 --term-budget 300 --outer-timeout 900`과
  **새 `--out` 디렉터리**를 사용한다. 기존 20/60초 표를 수정하지 않는다.
- timeout만 재측정하려면 해당 심볼을 별도 `--symbol` 목록으로 지정하고 새 디렉터리에
  기록한다. 이 선택 표본의 성공률을 전체 대상 성공률로 보고하지 않는다.

```bash
python3 spectec/experiments/rewrite/run.py summarize \
  --out /root/spectec-rewrite-encoding-experiments-20260930
```

### 생성 파일과 판정 해석

| 파일 | 내용 |
|---|---|
| `manifest.json` | 입력·도구 해시, 소스 HEAD/diff 해시, 예산과 구성 |
| `plan.json` | 고정 심볼 목록과 각 구성의 명령행 |
| `jobs/<id>/emit.stdout` | 실제 검사 입력과 동일한 설정으로 생성한 모듈/TRS |
| `jobs/<id>/emit.*`, `solve.*` | 생성·검사 명령행과 stdout/stderr |
| `jobs/<id>/record.json` | 해당 작업의 판정, 시간, 입력 크기·해시·규칙 수 |
| `results.tsv` | 완료된 작업의 비교 표 |
| `summary.json` | 구성별 판정 수, 성공 집합, 공통·단독 성공 집합, 시간 합계 |

CRC의 `NOT_APPLICABLE`은 펼치기의 WLL 전제를 만족하지 않는 경우다.
`DEGENERATE`는 규칙이 없는 경우이며 YES 집계에 넣지 않는다.
정수/길이 모델의 알려진 적용 범위 밖 입력은 `NOT_APPLICABLE`과 원인 로그로 보존한다.
그 밖의 번역·입출력 실패는 `ERROR`로 남긴다. 적용률과 증명률을 따로 보고한다.
도구 제한에 걸린 TIMEOUT과 외부 프로세스 제한에 걸린 TIMEOUT은 `reason`으로 구분한다.
`solver_reported_seconds`는 CLI가 보고한 검사 경과 시간이며 CPU 시간이 아니다.
`wall_seconds`에는 검사 명령의 번역·시작 비용이 포함되고,
`total_wall_seconds`에는 감사용 입력을 별도로 생성한 비용까지 포함된다.

### 코드 검증

```bash
cd /root/spectec-core/.worktrees/rewrite-experiments/spectec
TZ=Asia/Seoul opam exec --switch=spectecx -- dune runtest -j 1 \
  test/rewrite test/cli experiments/rewrite
```

등치의 생성자·필드 비교 결과, 다중 조건 바인더 전달, 생성자 이름 충돌,
CRC 적용 조건과 옵션 충돌을 검증한다. 드라이버 테스트는 가짜 검사기로
timeout·비정상 출력·재개·입력 변경·직렬 잠금을 검증하며 실제 증명을 수행하지 않는다.
코드 검증의 통과와 실제 전수 실험의 완료는 구분해 보고한다.
저장소 전체의 `dune runtest`에는 P4 인터프리터 전수 실행도 포함되므로,
기존 측정과 겹치지 않는 시점에 별도로 실행한다.

## 현재 검증 상태

2026-09-30 15:22 KST 기준:

- `bin/main.exe` 빌드와 rewrite·CLI·실험 드라이버의 Dune 테스트가 통과했다.
  드라이버 테스트는 23개다.
- 등치 테스트는 네 생성자와 두 필드 값으로 만든 8개 값의 모든 쌍을
  두 표현에서 검사했다. 각 결과를 독립적인 구체 값 등치와 대조했다.
- 기존 측정용 바이너리와 impty/P4의 Native·Structural 출력 4건,
  impty 기본 TRS 출력 1건이 바이트 단위로 동일했다.
- 실제 CLI로 impty 심볼 하나의 14개 구성 계획과 재개를 검증했다.
  13개 구성은 입력을 생성했고, 길이 모델 1개는 알려진 적용 범위 밖으로 거부됐다.
- 기존 측정 미완료 시 새 실행이 검사기를 호출하기 전에 거부되는 것을 확인했다.
- 새 Maude/AProVE 전수 측정은 아직 시작하지 않았다. 코드 변경은 별도 브랜치의
  미커밋 상태이며, 이 절의 검증 결과를 논문의 증명 성공률로 사용하지 않는다.

계획·입력 생성 검증 자료는
`/root/spectec-encoding-validation-kpny3glz/`에 보관했다.
