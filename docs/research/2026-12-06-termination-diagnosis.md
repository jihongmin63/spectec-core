# Termination 완료 결과와 4.4절을 위한 진단

2026-12-06 KST. 대상은 11월 14일 보관 번역기로 수행한 11월 25일 스윕과
[12월 6일 최종 스냅샷](../../paper/data/2026-12-06-134552/metadata.json)이다.
이 기록은 분석 결과이며, 번역기·명세·측정 결과는 수정하지 않았다.
후속 사용자 요청에 따라 4.4절과 Discussion에 분석 결과를 반영했고,
upstream 보고 이력도 아래에 추가했다.

4.4절의 두 질문을 **미증명 비용의 원인**과 **실제 원명세 결함의 증거**로 나누었다.
작은 미증명 함수 14행/13원정의에서는 새 비종료 증인을 찾지 못했다. 과거 증인과
수정 이력에서는 비종료 결함 3개 정의(빈 패턴 제거 2개, 폭 0 디코딩 builtin 1개)와
별도의 값 계산 결함 1개 정의를 확인했다. 모두 현재 측정 입력에서는 수정된 상태다.

사용자 지시에 따라 **번역 문제는 Discussion 자료**로 분리한다. 아래 합성 반례와
절 순서 중첩 사례는 원명세 버그 수에 포함하지 않는다. AProVE의 외부 solver 누락과
내부 메모리 오류는 비용 해석에 필요한 실행 환경의 제한으로 기록한다.

## 결과의 동일성과 모집단

[audit.py](2026-12-06-termination-diagnosis/audit.py)는 측정기를 실행하지 않고
최종 TSV와 각 작업의 `result.json` 6,120개를 대조한다. 판정과 checker seconds가
전부 일치했다. 스냅샷 TSV, 정의 목록, 보관 명세 전체, 번역기 실행 파일의
SHA-256도 기록과 일치했다. 별도 비교에서 보관 `.spectec` 파일들은 현재
`spectec/specs/p4`와도 모두 같았다. 이는 현재 HEAD의 **번역기**가 같다는 뜻은
아니다. 측정 번역기는 AL 진입점 이전 버전이다.

| 항목 | 확인된 수 |
|---|---:|
| 정의 | 1,020: 함수 795, 관계 225 |
| 정의와 검사기 조합 | 6,120 |
| 적어도 한 검사기가 YES | 718: 함수 690, 관계 28 |
| NO | 0 |
| YES가 없는 비어 있지 않은 정의 | 301: 함수 105, 관계 196 |
| 빈 관계 | 1: `ExternFunctionCall_eval_lctk`, 검사기마다 DEGENERATE |
| 검사 기록별 YES / MAYBE / TIMEOUT | 3,576 / 741 / 1,632 |
| RESOURCE_LIMIT / ERROR / DEGENERATE | 158 / 7 / 6 |

수치의 재계산 결과는 [summary.json](2026-12-06-termination-diagnosis/summary.json)에
있다. 718은 **방출 TRS의 증명 합집합**이다. 원명세 종료성 증명 수로 올릴 수 없다.
301은 비종료 정의 수가 아니라 비어 있지 않은 미증명 정의 수이다.

## 1. 미증명 사례는 왜 오래 걸리는가

### 먼저 비용과 판정을 구분

적어도 한 번 `MAYBE`를 받은 정의는 **531개**다. 그중 **242개**는 다른 검사기가
같은 방출 TRS에 `YES`를 냈다. 따라서 `MAYBE` 정의 531개 전체를 미증명 집합이나
버그 후보의 독립적인 모집단으로 취급하면 안 된다. 어떤 검사기도 증명하지 못한
비어 있지 않은 정의 301개는 `MAYBE`가 있는 289개와 없는 12개로 나뉜다.

| 검사기 | MAYBE 기록 수 | MAYBE 중앙값 | TIMEOUT 기록 수 |
|---|---:|---:|---:|
| AProVE | 6 | 1,380.8초 | 331 |
| NaTT | 38 | 165.0초 | 362 |
| NaTT++ | 191 | 19.5초 | 1 |
| Mint | 10 | 60.2초 | 425 |
| MU-TERM | 0 | 해당 없음 | 462 |
| NTI | 496 | 13.1초 | 51 |

최종 시도의 수치가 있는 checker seconds만 합하면 912.1시간이다. `TIMEOUT`은
816.1시간(89.5%), `MAYBE`는 39.4시간(4.3%), `YES`는 55.4시간(6.1%)이다.
나머지는 `ERROR` 시간이다. 이는 **checker 경과 시간의 합계**로, CPU 시간이나
스윕 실제 경과 시간이 아니다. 취소·재시도 비용, 전처리 시간, `seconds=None`인
메모리 취소 158건의 시간도 포함하지 않는다. 빠른 `MAYBE`는 증명에 근접했다는
뜻이 아니고, `TIMEOUT`은 30분 뒤에도 해결하지 못했다는 관측 중단이다.

재계산은 [cost_audit.py](2026-12-06-termination-diagnosis/cost_audit.py),
결과는 [cost-summary.json](2026-12-06-termination-diagnosis/cost-summary.json)에 있다.

### 작은 문제: 감소량을 계산 결과와 가드에서 복원해야 함

작다고 반드시 쉬운 것은 아니다. 아래의 규칙 수는 CTRS가 아니라 **방출 TRS** 기준이다.

| 사례 | TRS 규칙 수 | 원명세의 감소량 | 방출 규칙에서 필요한 논거 |
|---|---:|---|---|
| `$init_` | 79 | 자연수 `n` | `eq(n,0)=false` 아래에서 이진 산술 `sub(n,1)`이 더 작음 |
| `$strip_prefix_rec` | 62 | 텍스트 길이 | 패턴 길이가 양수이고 일치할 때 `drop(t,len(p))`가 더 짧음 |
| `$contains_prime` | 109 | `n_len - n` | 상한 가드와 `add(n,1)`을 결합해야 함; 재귀 인자 `n` 자체는 증가 |
| `$tableEntry_lpm_prefix_prime` | 185 | 비트 폭 `w` | `w>0` 가드와 이진 산술 감소를 연결해야 함 |

예를 들어 `init_`의 순환은 다음과 같다.

```text
d_init_(n) -> u_1(eq(n, bzero), n)
u_1(false, n) -> u_2(sub(n, bone), n)
u_2(n_prime, n) -> cons(n_prime, d_init_(n_prime))
```

`n_prime`이 작다는 사실은 변수 이름이나 직접적인 부분항 관계에 나타나지 않는다.
`bzero/bone/bd0/bd1`로 표현된 이진 수와 뺄셈 규칙의 의미를 통해 증명해야 한다.
`contains_prime`은 마지막에 `add(n,bone)`으로 재귀하므로 상한을 보지 않는 단순한
인자 감소 논거로는 충분하지 않다. 이는 **방출 규칙에서 확인한 증명 의무의 형태**이지,
검사기 내부 시간의 대부분이 특정 processor에서 소비됐다는 프로파일링 결과는 아니다.

과거의 관련 실험에서는 수정된 prefix/suffix의 일반 TRS와 integer 경로가 시간
초과였지만, 문자열을 길이로 추상화한 경로는 각각 0.8초와 16.5초에 `YES`였다.
[해당 행](2026-12-06-termination-diagnosis/historical-strip-outcomes.tsv)의
`term_145_2026-09-05.tsv`를 보면 된다. **길이 모델의 YES**라 원래 TRS의 종료성
증명으로 승격할 수는 없지만, 유용한 감소량을 명시하면 문제가 쉬워진다는 보조 증거다.
이번 6개 검사기 결과에 이 YES를 합치지 않았다.

### 큰 문제: 의존성 폐포와 반복되는 분석 입력

`Program_ok`는 CTRS 28,845규칙에서 TRS **38,746규칙**, helper **9,901개**로
늘어난다. lhs 머리에서 rhs에 나타나는 정의된 머리로 간선을 긋는 구문적 호출 그래프에는
순환 성분이 611개 있고, 가장 큰 성분에는 helper를 포함해 495개 머리가 있다.
이는 AProVE의 dependency-pair 그래프나 611개의 독립적인 증명 의무를 센 값이 아니다.
전역적인 분석 입력의 크기와 상호 재귀 구조를 보여 주는 지표다.

또한 `$cast_op`, `$cast_int`, `$default`를 보관 실행 파일로 각각 방출했더니
**세 TRS가 바이트 단위로 같았다**. 모두 2,186규칙, 392개 helper이며 SHA-256은
`bead5862699acc6dcc6d8b32526beb0b068a6f2f0cc3b0840d1985bd64a82f82`다.
따라서 여러 정의의 미증명은 독립적인 버그 여러 개를 뜻하지 않는다. 공유 의존성
폐포 하나가 여러 행에 반복되며, 측정 비용도 반복된다. 같은 크기인 다른 정의까지
동일한 TRS라고 추정하지 않았다.

분해의 효과에 대한 과거 증거도 있다. 9월 2일 `Program_ok`의 미해결 child 70개를
별도로 측정한 [TSV](../../sweeps/program_ok_children_0902.tsv)는 46개 `YES`,
24개 `TIMEOUT`이며, YES의 중앙값은 4.7초다. 전체 실행에서 열려 있던 child가
모두 어려운 문제는 아니었다. 다만 이 실험은 과거 revision이고 현재 1,020개
정의 실험의 재측정이나 현재 분해 효과의 예측값은 아니다.

### 환경 실패와 아직 확인하지 못한 원인

아래 로그 감사에서 AProVE 내부 OOM 205건, yices 실행 실패 424건을 확인했다.
따라서 미증명을 전부 순수한 수학적 난이도로 설명할 수 없다. 반대로 이 오류를
없애면 몇 건이 증명되는지도 아직 모른다. 환경을 바꾼 대조 실험은 수행하지 않았다.
AProVE TIMEOUT의 stdout에는 proof tree가 남지 않는 사례가 있고, NaTT++의
MAYBE stdout은 판정 한 줄뿐이므로 현재 기록만으로 정확한 내부 병목을 확정할 수 없다.

4.4절에서는 **가드와 수치·길이 감소를 결합하는 의무**, **큰 공유 폐포**, **환경 실패**를
근거 수준과 함께 설명할 수 있다. 모든 미증명의 원인이 규명됐다고 쓰면 안 된다.

## 작은 미증명 함수의 원명세 분석

선정 규칙은 비어 있지 않고 모든 검사기에서 YES가 없는 함수들을 CTRS 규칙 수,
이름 순서로 정렬한 뒤 처음 14개를 택하는 것이다. 크기는 55–171규칙이다.
이는 작은 원인을 먼저 추적하는 목적 표본이며, 전체 모집단의 무작위 표본이 아니다.
[정의 목록](2026-12-06-termination-diagnosis/selected-definitions.tsv)과
[84개 판정](2026-12-06-termination-diagnosis/selected-outcomes.tsv)을 보존했다.

| 함수군 | 측정 정의 수 | 원명세에서 감소하는 양 |
|---|---:|---|
| `$strip_prefix_rec`, `$strip_suffix_rec` | 2 | 양수 길이 패턴이 일치할 때 제거되는 텍스트 길이 |
| `$init_`, `$repeat__strict`, `$repeat__value`, `$fresh_typeIds` | 4 | 재귀 인자인 자연수 `n`; 0이 아닌 경우 `n - 1` |
| `$contains`, `$contains_prime` | 2 | helper의 `n_len - n`; `n < n_len` 아래에서 `n + 1` |
| `$replace_text`, `$replace_text_prime`, `$replace_text_except`, `$replace_text_except_prime` | 4 | 변경하지 않는 `n_len`과 증가하는 `n`의 차이 |
| `$tableEntry_lpm_prefix`, `$tableEntry_lpm_prefix_prime` | 2 | `w > 0` 아래에서 감소하는 비트 폭 `w` |

근거는 측정 명세의
[stdlib](../../sweeps/termination-full-30m-20261125-153402/spec/0-aux/0.0-stdlib.spectec),
[fresh_typeIds](../../sweeps/termination-full-30m-20261125-153402/spec/2-static-runtime/2.0-domain.spectec),
[LPM helper](../../sweeps/termination-full-30m-20261125-153402/spec/5-typing/5.02.2-typing-table-context.spectec)이다.
자연수 연산과 유한 문자열 primitive가 반환하거나 오류로 종료한다는 원래 의미에서
각 재귀는 위의 자연수 측도를 감소시킨다. wrapper는 helper를 한 번 호출한다.
이 논거는 성공적인 결과의 존재, 범위 밖 인자의 처리, 문자열 함수의 기능 정확성까지
보장하지 않는다. 특히 부분 함수의 오류 종료는 비종료와 별개의 성질이다.

`repeat__strict`와 `repeat__value`는 같은 원정의의 두 특수화이므로 이 14행은
원정의 13개에 해당한다. 이 구분을 4.3절의 특수화 통합 TODO와 맞춰야 한다.

이들에서 새 **원명세 비종료** 증인은 발견하지 않았다. 그렇다고 이 14개 방출 TRS가
모두 종료한다거나, 미증명의 원인이 모두 하나의 검사기 한계라고 결론내린 것은
아니다. 원명세 측도가 무sort TRS의 모든 항·모든 보조 함수 시작점에서도
성립하는지는 별도 문제다. 나머지 비어 있지 않은 미증명 정의
[287개](2026-12-06-termination-diagnosis/remaining-definitions.tsv)는 이번에 개별
진단하지 않았다. 따라서 아직 전체에 대한 `k/N` 버그 빈도를 쓰지 않는다.

## Discussion 자료: 재현된 번역 문제

논문 3.3절과 Discussion에 이미 기술한 inlined condition 문제를 **측정에 사용한
실행 파일 자체**로 재현했다. 입력은 P4 사례가 아닌, 원인을 격리하기 위한 합성
[명세](2026-12-06-termination-diagnosis/equality-loop.spectec)이다.

```text
dec $identity(nat) : nat
def $identity(n) = n
dec $pair(nat) : (nat, nat)
def $pair(n) = (n, n)
dec $loop(nat) : nat
def $loop(n) = $loop(n)
  -- if (n, n') = $pair(n)
  -- if n' = $identity(n)
```

`loop(0)`에서는 `pair(0)=(0,0)`이고 `identity(0)=0`이므로 두 전제가 참이다.
그 뒤 같은 `loop(0)`을 다시 호출한다. 같은 유한 전제 평가를 무한히 반복한다는
것이 비종료 증인이며, 시간 초과 자체를 비종료의 증명으로 삼지 않았다.

측정 번역기의 [방출 TRS](2026-12-06-termination-diagnosis/equality-loop.trs)는 다음과 같다.

```text
d_identity(n) -> n
d_pair(n) -> tuple(n, n)
d_loop(n) -> u_1(d_identity(n), n)
u_1(crcv1, n) -> u_2(d_pair(n), n, crcv1)
u_2(tuple(n, d_identity(n)), n, crcv1) -> d_loop(n)
```

`d_loop(bzero)`에서 `d_pair(bzero)`를 평가하면 `tuple(bzero,bzero)`가 된다.
마지막 규칙은 `tuple(bzero,d_identity(bzero))`를 요구한다. 규칙의 패턴 안에서
`d_identity`를 평가하지 않으므로 그 시작점의 재귀 연결이 끊어진다.
복원된 `crcv1`은 후속 패턴의 `d_identity(n)` 대신 쓰이지 않고 버려진다.

| 원명세 / 실험 | NTI | NaTT++ | IL 인터프리터 |
|---|---|---|---|
| 위의 함수 호출을 포함한 등식 | YES, 0.112s | YES, 0.014s | `Probe(0)` 진입 후 4초 안에 미반환 |
| 전제 한 곳만 `n' = n`으로 변경 | NO, 0.189s | MAYBE, 0.048s | `Probe(0)` 진입 후 4초 안에 미반환 |
| 원래 전제에서 본문만 `loop(n)` 대신 `n` 반환 | 미측정 | 미측정 | 0 반환, 0.006s |

NTI의 대조군은 `loop → pair를 검사하는 helper → loop` 순환에 대한
[비종료 증명](2026-12-06-termination-diagnosis/equality-direct-probe-proofs/nti/_loop-d139fdeaf358fbb04de0743b9904c79b.stdout)을 남겼다.
파일명에 의존하지 않는 재현 경로는 아래에 있다. 두 입력을 같은 NTI로 비교했으므로
검사기를 바꾼 효과와 조건 표현을 바꾼 효과를 혼동하지 않는다.

인터프리터는 설치된 `spectec d5dd138`, OCaml 5.1.1, `Interp.eval_il`을 사용했다.
측정 실행 파일의 내장 인터프리터와 동일한 빌드라는 주장은 하지 않는다.
[호출 코드](2026-12-06-termination-diagnosis/interp_probe.ml),
[환경 식별](2026-12-06-termination-diagnosis/interpreter-identity.json), 각 `.interp.log`를
보존했다. 판정은 보관된 측정 번역기와 검사기들로 얻었다.

판정 자체는 서로 모순되지 않는다. 서로 다른 TRS에 대한 YES/NO이며,
**문제는 원명세 계산을 방출 TRS가 일반적으로 모사하지 못한다는 것**이다.
이 합성 사례를 P4 버그 수에 더하지 않는다. 718개의 P4 YES가 각각 잘못됐다는
뜻도 아니다. 다만 일반적인 `TRS YES ⇒ 원명세 종료` 주장을 이 파이프라인에
적용할 수 없다는 구체적인 반례다.

관련 경로는 `Crc_surface.fold_premise_binders`의 계산식 치환,
`Termination.proof_surface`의 `rebind_stuck_guards`,
`Unravel.unconditional_rules`의 조건 우변을 helper lhs로 옮기는 단계다.
수정 방향은 계산된 바인딩을 후속 조건에서도 공유하도록 복원하거나, 등식 양변의
평가를 보존하는 것이다. 이번 작업에서는 구현하지 않았다.

## 판정 뒤에 숨은 검사 환경의 실패

각 작업에서 최종 결과가 선택한 attempt의 stderr만 감사했다. 이전 실패 attempt와
단독 재측정을 섞지 않았다. 모든 경로와 첫 오류 메시지를
[log-audit.json](2026-12-06-termination-diagnosis/log-audit.json)에 보존했다.

| AProVE stderr의 현상 | YES 기록 | MAYBE 기록 | TIMEOUT 기록 | 합계 |
|---|---:|---:|---:|---:|
| `Cannot run program "yices"` | 360 | 6 | 58 | 424 |
| `OutOfMemory` | 20 | 6 | 179 | 205 |

두 행은 겹친다. 하나 이상의 현상이 있는 AProVE 작업은 573개다.
구체적인 메시지는 `java.lang.OutOfMemoryError: Java heap space`와 내부 processor
중단을 포함한다. 이것은 supervisor가 기록한 158개 `RESOURCE_LIMIT`와 별개다.
예를 들어 `$contains`의 최종 AProVE MAYBE 로그에 yices 누락과 heap 오류가
둘 다 있다.

따라서 `TIMEOUT`을 모두 순수한 탐색 난이도 탓으로, `MAYBE`를 모두 정상 환경에서의
알고리즘 한계로 설명할 수 없다. 한편 오류가 남아도 다른 processor로 YES에
도달한 경우가 있으므로 이 기록만으로 해당 YES를 취소하지 않는다.
solver를 설치하거나 메모리를 바꾸면 증명이 늘어난다는 인과관계도 아직 측정하지
않았다. 이를 검증하려면 환경 변수를 하나씩 바꾼 독립 실험이 필요하며, 기존
완료 컬럼에 일부 재측정 결과를 덧씌우면 안 된다.

NaTT ERROR 7개는 모두 `process signal -8`, 빈 stdout/stderr다. 이 숫자는
OCaml `Unix.WSIGNALED` 표현이며 `Sys.sigpipe = -8`이다. 즉 **SIGPIPE**이지
OS signal 8이나 SIGKILL/OOM 판정이 아니다. 어느 pipe의 상대 프로세스가 먼저
종료했는지는 이 로그만으로 알 수 없다. 명세 오류로 분류할 근거는 없다.
각 정의와 원본 result 경로는 `summary.json`의 `error_records`에 있다.

## 2. MAYBE 사례 중 실제 버그는 몇 개였는가

**현재 표본에서 새 비종료 결함은 0개이며, 과거에는 종료성 결함 3개 정의/2개 유형이
확인됐다.** 별도로 조사 중 발견한 값 계산 결함 1개 정의가 있다. 과거 네 정의를
현재 MAYBE 531개의 분자에 넣을 수는 없다. revision도 다르고, 원래 신호도
MAYBE·TIMEOUT·수동 실행 관찰로 다르기 때문이다.

| 과거 정의 | 결함과 증인 | 판정과 발견의 관계 | 현재 상태 |
|---|---|---|---|
| `$strip_prefix_rec` | `("x", "")`에서 같은 인자로 자기 재귀 | 수정 전 termination MAYBE 행 확인 | `87ec9d37`에 양수 길이 가드 추가 |
| `$strip_suffix_rec` | `("x", "")`에서 같은 인자로 자기 재귀 | 수정 전 termination TIMEOUT 행 확인 | 같은 커밋에서 수정 |
| `$bitstr_to_int` | `(w,n)=(0,0)`에서 `0 → -1 → 0` 진동 | 의존 slice의 TIMEOUT 조사; builtin 자체는 현재 스윕의 독립 root가 아님 | `442054ee`에서 `w<=0` 경계 처리 |
| `$un_minus` | 이전 unsigned 절이 `8 W 0`을 `8 W 256`으로 계산 | 앞의 폭 0 조사 중 발견한 **값 오류**; 종료성 반례가 아님 | `835b20fd`의 명세 동기화에 수정 포함 |

따라서 엄밀히 **수정 전 MAYBE 기록을 확인한 과거 비종료 결함은 prefix 1개**다.
이는 suffix에 MAYBE가 나온 적이 없다는 뜻이 아니다. 수정 후 현재 스윕에서는
두 helper 모두 NaTT·NTI·NaTT++의 MAYBE 기록이 있다.
MAYBE/TIMEOUT 진단을 넓게 묶으면 종료성 결함 3개 정의다.
원명세 `.spectec`만 세면 prefix/suffix 2개이고, builtin 참조 구현을 포함하면
3개다. 값 오류까지 개발 중 발견 사례에 포함하면 4개 정의/3개 유형이다.
이는 조사 이력에서 증거를 찾은 수이지, 전체 버그 목록의 완전성이나 검출률을 뜻하지 않는다.

**최초 조사 경로와 판정 이력도 다르다.** 8월 12일의
[조사 기록](../../spectec/lib/rewrite/todo.md:1913)은 잔여 TIMEOUT을 분류하다가
prefix/suffix의 빈 패턴 루프를 확인했다고 적고 있다. 이후 수정 전 prefix에는
8월 22일과 9월 1일 MAYBE가 기록됐다. 따라서 “TIMEOUT 조사에서 발견했다”와
“수정 전 MAYBE를 받은 사례다”가 동시에 성립하며, MAYBE가 최초 발견을
촉발했다고 주장하지는 않는다. Table 3의 열 제목도 `Pre-fix evidence`로 한정했다.

### 이번에 추가한 인터프리터 재현

과거 보고서만 인용하지 않고, 수정 커밋 전후의 **원래 정의·native 함수**를 추출해
동일한 설치 IL 인터프리터에서 직접 호출했다. 원문 추출 revision과 빌드 명령,
입력, stdout을 모두 남겼다. P4 frontend부터의 전체 실행이 아니라 감소된
명세의 직접 IL 호출이며, 설치 인터프리터의 버전 제한은 앞에서 명시한 것과 같다.

| 대조 실험 | 수정 전 관찰 | 수정 후/대조군 관찰 |
|---|---|---|
| prefix, suffix 각각 `("x", "")` | 각각 4초 미반환 | 각각 약 0.01초에 `"x"` 반환 |
| 옛 prefix, suffix 각각 `("x", "x")` | 각각 약 0.01초에 빈 문자열 반환 | 비빈 패턴에서 정상 진행하는 대조군 |
| native decode `(0,0)` | 4초 미반환 | 약 0.01초에 0 반환 |
| native decode 대조군 | 옛 `(1,0)`은 0 반환 | 수정 후 `(4,9)`는 −7 반환 |
| `$un_minus(8 W 0)` | `8 w 256` 반환 | `8 w 0` 반환 |

[strip 재현 결과](2026-12-06-termination-diagnosis/historical-strip/results.json),
[numeric 재현 결과](2026-12-06-termination-diagnosis/historical-numeric/results.json)를 참조한다.
시간 초과 자체를 비종료 증명으로 삼지 않는다. prefix/suffix는 참인 가드와 항등
strip 뒤 같은 인자를 재호출하며, decode는 유한한 두 상태 사이를 되돌아간다는
소스 수준 순환이 증인이다. 인터프리터 실행은 그 증인과 수정의 효과를 뒷받침한다.

`un_minus`는 [P4-16 v1.2.5 §8.6](https://p4.org/wp-content/uploads/sites/53/2024/10/P4-16-spec-v1.2.5.html)의
unsigned 연산 폭 유지·wraparound 규칙과 맞지 않는 값이었다. 옛 W 절에 빠져 있던
`int_to_bitstr`가 수정된 절에는 있다. 이 사례는 종료성과 합류성만으로 값의 정확성까지
보장하지 못한다는 점을 보여 주며, termination MAYBE의 원인으로 설명하면 안 된다.

원래 P4 실행 증거는 [과거 증인](../../sweeps/witness/WITNESSES.md)과
[bit0 보고서](../../sweeps/witness/ISSUE-bit0-divergence.md)에 있다. prefix/suffix는
원명세의 호출부가 없어 직접 helper 입력에서만 재현됐고, decode와 negation에는
두 줄 P4 증인이 기록돼 있다. 이번 보관 실행 파일은 P4 target plugin이 없어서
전체 P4 재실행에 실패했다([로그](2026-12-06-termination-diagnosis/bit0-current.log)).
이번 직접 IL 재현을 새 P4 end-to-end 실행으로 표현하지 않는다.

버그 수정과 판정 변화도 구분해야 한다. 수정 전 prefix는 AProVE에서 8월 22일
MAYBE 675.5초, 9월 1일 MAYBE 649.9초였다. 9월 4일 양수 길이 가드가 있는
기록에서도 MAYBE 1,203.3초였다. 같은 과거 AProVE 측정에서 suffix는 수정 전후
모두 TIMEOUT이다([원시 판정 행](2026-12-06-termination-diagnosis/historical-strip-outcomes.tsv)).
현재 수정된 명세의 판정은 다음과 같다.

| 정의 | NaTT | NTI | NaTT++ | AProVE / MU-TERM / MINT |
|---|---|---|---|---|
| `$strip_prefix_rec` | MAYBE 15.438초 | MAYBE 1.512초 | MAYBE 0.487초 | 모두 TIMEOUT |
| `$strip_suffix_rec` | MAYBE 146.628초 | MAYBE 1.413초 | MAYBE 2.423초 | 모두 TIMEOUT |

[현재 스윕 원시 판정](../../paper/data/2026-12-06-134552/termination.tsv)이 근거다.
따라서 “suffix는 TIMEOUT만 나왔다”는 설명은 과거 보관한 수정 전 기록에만
한정해야 한다. 환경과 실행 시점이 달라 시간 차이의 인과를 비교할 수는 없지만,
**버그가 고쳐져도 MAYBE와 TIMEOUT이 남을 수 있음**은 확인된다.

### 버그 집계에서 제외할 절 순서 사례 — Discussion

`$write_value_from_bits'`의 `n_var=0` 중첩은 옛 문서에서 실제 결함으로 불렸다.
그러나 수정 커밋 `cfe6ee8e`는 “Interpreter behaviour is unchanged”라고 명시한다.
첫 성공 절을 고르는 인터프리터에서는 앞 절이 일반 절을 가린다. 현재 논문의
의미 기준에서는 그 순서를 없앤 CTRS와의 차이이므로, 원명세 실행 버그로 세지 않는다.

게다가 가드를 추가한 후에도 base CRC는 MAYBE였고, normalized CRC는 전후 모두
YES였다. [당시 정정](../../verification-notes.md)은 tuple 바인더의 determinacy
critical pair가 남은 MAYBE의 원인이라고 설명한다. 이 사례를 “CRC가 실제 비합류
원명세 버그 하나를 검출했다”로 서술하면 판정의 원인과 번역 의미를 둘 다 혼동한다.
절 선택 의미와 번역 표현의 차이를 설명하는 Discussion 사례로만 남긴다.

## 4.4절에 반영할 내용

권장 제목은 `Diagnosis of Unproved Results and Historical Bugs`이다. 현재 제목
`Confirmed Specification Bugs`는 비용·미증명 분석을 함께 담기에는 좁다.

1. **현재 미증명 분석:** 301개 중 작은 함수 14행/13원정의를 선정한 규칙,
   자연수·길이 감소 논거, 새 비종료 결함 0개와 미조사 287개를 밝힌다.
2. **왜 어려운가:** 작은 산술·문자열 사례와 큰 공유 폐포 사례를 한 개씩 설명한다.
   MAYBE가 빠를 수 있다는 관측과 TIMEOUT에 집중된 비용을 구분한다.
3. **개발 중 확인한 과거 결함:** 종료성 결함 3개 정의와 값 오류 1개 정의의
   revision·증인·수정 이력을 표로 제시한다. 실제 P4에서 도달한 사례와 호출부 없는
   helper 사례를 구분한다. 수정 전 MAYBE 기록을 확인한 사례는 prefix 1개이며,
   수정 후에는 두 helper 모두 MAYBE를 받는다는 점을 구분한다.
4. **집계의 한계:** 현재 미증명 집합과 과거 버그를 합친 검출률을 만들지 않는다.
   14개에서 비종료 증인을 못 찾았다는 사실을 모든 종류의 기능 버그 부재로 바꾸지 않는다.

번역 반례와 first-success 중첩 문제는 **Discussion에 배치**했다. 실행 환경 오류는
4.4절 비용 설명에 포함했다. 4.4절의 선택·진단·과거 버그 placeholder를 실제 결과로
대체했고, 과거 보고 PR과 로컬 수정 revision을 연결했다.

## Upstream 보고 여부 확인 — 2026-12-06 KST

GitHub REST API로 `kaist-plrg/p4-spectec`의 열린/닫힌 issue·PR 514개(6페이지)와
issue 댓글 337개(4페이지)를 조회했다. 관련 PR은 개별 endpoint에서 `merged`,
base branch, 병합 시점도 확인했다. 아래 항목은 모두 **`jihongmin63`가 작성**했다.
원문·댓글·메타데이터는 [upstream-reports.json](2026-12-06-termination-diagnosis/upstream-reports.json)에 있다.

| 사례 | 기존 보고 | 확인한 upstream 상태 |
|---|---|---|
| 폭 0 decode와 unsigned negation | [PR #284](https://github.com/kaist-plrg/p4-spectec/pull/284), 8월 20일 16:50 KST | 같은 날 20:59 `concrete`에 병합 |
| 위 두 결함의 main 반영 | [PR #287](https://github.com/kaist-plrg/p4-spectec/pull/287), 8월 21일 10:23 KST | 8월 22일 21:08 `main`에 병합 |
| 빈 prefix/suffix 루프 | [PR #293](https://github.com/kaist-plrg/p4-spectec/pull/293), 9월 5일 19:11 KST | 현재 open, 미병합 |
| write-value 절 중첩 | [Issue #168](https://github.com/kaist-plrg/p4-spectec/issues/168), 7월 1일 13:25 KST 및 [PR #169](https://github.com/kaist-plrg/p4-spectec/pull/169) | issue closed; PR은 8월 23일 15:14 `main`에 병합 |

따라서 네 과거 결함 정의는 모두 이미 upstream에 **PR로 보고**했다. 종료성 결함에
대해 별도 issue 번호가 없는 것은 미보고를 뜻하지 않는다. #284가 `concrete`에
병합된 뒤 maintainer가 `main`을 대상으로 다시 제출해 달라고 요청한 댓글이
#287과의 연결을 확인한다. #293의 미병합 상태와 로컬 평가 명세에 가드가
존재한다는 사실도 구분한다.

도달성 기록 역시 저장소를 구분해야 한다. 로컬 과거 조사에서는 두 helper의
호출부가 없었다. PR #293 본문도 빈 패턴을 넘기는 prefix 호출을 확인하지
못했다고 적고 있다. **빈 패턴으로 도달하는 P4 실행**은 제시되지 않았으므로,
논문은 직접 helper 호출에서 재현한 루프로 서술했다.

## 재현

저장소 루트에서 원시 로그 감사만 다시 실행한다.

```bash
TZ=Asia/Seoul python3 docs/research/2026-12-06-termination-diagnosis/audit.py
TZ=Asia/Seoul python3 docs/research/2026-12-06-termination-diagnosis/cost_audit.py
```

합성 사례의 checker 실행은 하나씩 수행한다. 이 명령은 원래 스윕 TSV에 쓰지 않는다.

```bash
export TZ=Asia/Seoul
export PATH="$PWD/spectec/tools/z3:$PATH"
export SPECTEC_NTI_BIN="$PWD/spectec/tools/nti/runme"
export SPECTEC_NATTPP_BIN="$PWD/spectec/tools/nattpp/bin/natt++"
DIAG_BIN="$PWD/sweeps/termination-full-30m-20261125-153402/bin/spectec"
DIAG_DIR="$PWD/docs/research/2026-12-06-termination-diagnosis"
"$DIAG_BIN" termination --symbol '$loop' --tool nti --timeout 10 \
  "$DIAG_DIR/equality-loop-probe.spectec"
"$DIAG_BIN" termination --symbol '$loop' --tool nti --timeout 10 \
  "$DIAG_DIR/equality-direct-probe.spectec"
```

설치된 IL 인터프리터 API용 runner는 `interpreter-identity.json`의 빌드 명령으로
임시 경로에 컴파일할 수 있다. 입력은 `equality-*-probe.spectec`이다.
각 무한 재귀 실행에는 외부 제한 시간을 반드시 적용한다.
