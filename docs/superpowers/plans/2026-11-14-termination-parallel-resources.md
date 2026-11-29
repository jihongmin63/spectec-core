# P4 종료성 도구 병렬 비교 — 승인된 실행 계획

> 구현: 현재 작업 공간에서 직접 수행하고 커밋하지 않는다. `superpowers:executing-plans`와 검증 절차를 적용한다.

**Goal:** 현재 P4의 1,020개 심볼을 6개 prover로 비교하고, 도구별 진행과 부분 결과를 계속 열람할 수 있게 한다.

**Architecture:** 독립 큐 6개를 병렬로 실행하고 각 도구 안에서는 한 번에 심볼 하나만 검사한다. 기존 CLI와 고정 명세·도구를 사용하며, 별도 감독 프로세스가 자원 감시·단계 전환·전체 마감을 관리한다.

**Tech Stack:** 기존 OCaml CLI, Python 표준 라이브러리, Linux CPU affinity 및 읽기 전용 메모리 지표.

**Spec:** 사용자 확정: 전체 P4 relation·함수, 심볼·도구당 30분, 도구별 병렬, 중간 결과 공개, 최초 시작부터 7일 중단. 2026-11-14 추가 승인에 따라 도구별 8GiB 강제 제한은 제외하고 CPU·시간 제한과 전체 메모리 감시를 사용한다. cgroup 쓰기 권한은 필요하지 않다.

## Global Constraints

- 대상: 기존 고정 P4 스냅샷의 relation 225개와 특수화된 함수 795개, 총 1,020개. 6개 도구를 합해 6,120건이다.
- prover 실행 벽시계 제한 1,800초. 기존 CLI에서 명세 로딩·slice 생성·입력 인코딩은 별도이므로 전체 실행 시간과 구별한다.
- 절대 마감: **2026-11-21 16:32:44 KST**, epoch `1795246364.6612613`. 준비·중지 시간도 포함하며 재개·새 디렉터리로 연장하지 않는다.
- 기존 600초 직렬 결과 1,243행은 보존한다. 새 측정의 빈 TSV에서 전체를 다시 시작하며 사전 점검 결과도 섞지 않는다.
- TIMEOUT/MAYBE는 미증명이다. 과근사 TRS의 NO를 원명세 비종료의 확정 증거로 취급하지 않는다.
- 다른 프로세스를 이동·종료하거나 서버 전역 governor·SMT·cgroup 설정을 바꾸지 않는다. 이번 작업과 무관한 파일 및 기존 결과를 수정하지 않는다.

## 자원 배정

확인한 서버: AMD Ryzen 9 9950X, 물리 코어 16개·논리 CPU 32개, 환경 메모리 한도 80GiB, swap 한도 0. SMT 형제는 CPU i와 i+16이다. L3는 0–7/16–23과 8–15/24–31의 두 그룹이며 각각 32MiB이다.

| 도구 | 물리 코어 | 허용 논리 CPU | L3 |
|---|---|---|---|
| AProVE | 0, 1 | `0,1,16,17` | 0 |
| NaTT | 8, 9 | `8,9,24,25` | 1 |
| MU-TERM | 2, 3 | `2,3,18,19` | 0 |
| NTI | 10, 11 | `10,11,26,27` | 1 |
| MINT | 4, 5 | `4,5,20,21` | 0 |
| NaTT++ | 12, 13 | `12,13,28,29` | 1 |
| 감독·다른 작업용 여유 | 6, 7, 14, 15 | `6,7,14,15,22,23,30,31` | 양쪽 |

각 도구는 물리 코어 2개와 SMT 형제까지 논리 CPU 4개를 사용한다. 두 캐시 그룹에 도구가 3개씩 들어간다. 먼저 완료한 도구의 자원을 다른 도구에 넘기지 않는다. 다른 작업의 CPU 접근을 독점적으로 차단하는 설정은 아니므로 외부 부하와 공유 메모리 대역폭의 영향은 남는다.

Java 도구 AProVE·NTI에는 `JDK_JAVA_OPTIONS=-XX:ActiveProcessorCount=4`를 적용한다. 추가 JVM heap 상한은 지정하지 않는다. 도구의 증명 전략과 기존 stack 설정은 유지한다. 이 옵션은 thread-pool 산정에 쓰이며 실제 CPU 허용 범위는 affinity로 적용한다.

## 메모리 감시 — 강제 상한이 아님

운영 모드 `system_watchdog`, `memory_max_bytes=null`. 도구별 8GiB RSS 중단과 JVM `-Xmx5g` 제안은 채택하지 않았다. 각 도구의 프로세스 트리 RSS 합, 관측 최대 RSS, 표본 CPU 시간을 기록한다. RSS 합은 공유 메모리를 중복 계산할 수 있고 순간 peak를 놓칠 수 있다.

1초마다 전체 환경을 읽고 다음 중 하나면 새 작업을 시작하지 않으며 실행 중인 측정 프로세스만 정리한다.

- 호스트 `/proc/meminfo`의 `MemAvailable`이 8GiB 미만.
- cgroup 한도에서 작업 메모리 추정치를 뺀 여유가 12GiB 미만. 작업 메모리는 `max(0, memory.current - inactive_file - slab_reclaimable)`로 추정한다.

파일 캐시를 모두 사용 중인 작업 메모리로 계산해서 불필요하게 멈추지 않게 한다. 다만 캐시 회수는 즉시 보장되지 않고 1초 사이 급증도 막지 못하므로 이 방식은 hard limit이 아니다. 부족이 감지되면 `resource_limited`와 관측값을 남기고 결과를 보존하며 자동 재시작하지 않는다.

## 실행 단계와 점검 기준

- `pilot-serial`: `$join_text`(13 rules), `$definable_constructor`(1,144 rules), `Program_ok`(28,845 rules)를 각 도구에 120초, 도구도 직렬로 실행한다.
- `pilot-parallel`: 같은 입력·CPU·메모리 정책·120초 제한으로 6개 도구를 병렬 실행한다. 동시 실행 수만 바꾼다.
- `pilot-long`: `Program_ok`를 각 도구에 1,800초까지 병렬 실행해 긴 작업의 메모리와 정리를 점검한다.
- `full`: 사전 점검이 통과하면 빈 결과 TSV로 1,020개 전체 심볼을 도구별 1,800초 조건에서 실행한다.

사전 점검의 최대 prover 예산은 36분 + 6분 + 30분 = 72분이며 전처리는 별도이다. 모두 기존 전체 마감 안에서 수행한다. slice 크기는 난도의 증거가 아니다.

사전 점검의 ERROR, 감독 오류, 자원 부족, 중단 요청이 있으면 다음 단계로 넘어가지 않는다. TIMEOUT/MAYBE/NO 자체는 운영 실패가 아니다. 둘 다 YES이고 직렬 시간이 5초 이상인 조합만 병렬/직렬 비율을 계산한다. 중앙값 1.20 초과 또는 개별 1.50 초과는 조사 대상으로 보고 자동 본 측정을 보류한다. 단일 실행 진단이며 통계적 주장으로 해석하지 않는다. 적격 조합이 없으면 감속률 미확인으로 표시한다.

## 결과·마감·재개

- 새 실험 디렉터리에 frozen binary/spec/code, 입력 manifest, 단계별 config, 도구별 results/proofs/tmp/logs를 저장한다.
- 각 TSV는 해당 CLI 하나만 쓰고 결과 직후 flush한다. 서로 다른 설정·단계·도구의 행을 한 재개 파일에 합치지 않는다.
- 루트 STATUS.txt/progress.json/summary.tsv는 현재 단계를 보여 주며 15초마다 갱신한다. 각 단계 및 도구의 세부 결과도 직접 확인할 수 있다.
- 전체 완료 수, 도구별 verdict·미측정 수, 공통 완료 및 공통 YES 집합, 현재/다음 미기록 심볼, RSS·CPU 표본값, 마지막 갱신, 마감과 중단 이유를 표시한다.
- 결과에서 추정한 다음 심볼을 실제 solver 시작 이벤트로 표시하지 않는다. worker 누적/표본 자원을 개별 심볼의 정확한 자원량으로 표시하지 않는다.
- stop.request와 SIGTERM/SIGINT, 절대 마감에 신규 시작을 금지한다. TERM 뒤 최대 2초 유예 후 남은 측정 자식을 KILL하고 고아·종료 중 생성된 자식까지 정리한다. 각 worker도 마감을 독립 감시한다.
- 감독자의 비정상 종료나 자원 부족은 완료로 표시하지 않는다. 결과 행이 없는 중단 작업은 미측정으로 남긴다. TIMEOUT 등의 결과 때문에 CLI가 exit 1을 반환해도 전체 행이 정상 저장됐으면 측정 완료로 볼 수 있다.
- 재개 시 파일 잠금, 기존 PID/start-time/boot-id, topology, 환경·입력·코드 지문 및 원래 마감을 확인한다. 재부팅 후 자동 재개하지 않는다.

## 시간과 비교 해석

모든 검사가 30분을 소진하면 도구별 510시간, 6개 큐 병렬에서도 약 21일 6시간 + 전처리·시작 시차이다. 7일 내 완료는 보장하지 않는다. 실제 남은 시간은 항상 원래 마감에서 현재 시각을 뺀 값이다.

초기의 쉬운 slice 평균을 전체 ETA로 외삽하지 않는다. 중간 성공률은 완료한 집합이 다를 수 있으므로 공통 완료 집합과 미측정 수를 함께 표시한다. 공통 YES 시간 비교는 현재 CPU 배정과 메모리 정책하의 병렬 결과이다. 기존 600초 직렬 결과와의 차이를 timeout 증가 하나의 효과로 해석하지 않는다.

## 구현 작업 및 검증

- [x] 자원 검증·프로세스 측정: termination_parallel_resources.py. SMT 겹침, topology 변경, 마감 경과, 메모리 캐시/여유 추정 테스트.
- [x] 도구별 worker: termination_parallel_worker.py. affinity 상속, 결과 보존, 중단·마감·고아·자원 부족, 설정 변경 거부 테스트.
- [x] 부모 감독과 보고: termination_parallel.py, termination_parallel_report.py. 실제 동시 실행, 도구별 파일, 공통 집합, 이전 실행 보호 테스트.
- [x] 단계 전환: termination_parallel_workflow.py. 사전 점검 실패 시 full 차단, 감속 비교 대상 필터 테스트.
- [x] 최종 독립 검토에서 중요한 문제를 수정하고 기존 감독 테스트와 새 전체 테스트를 통과시킨다. 31개 통과, 이전 완료 상태로 새 worker 실패가 가려지는 오류를 재현 후 수정했다.
- [x] 고정 스냅샷을 새 디렉터리에 준비하고 실제 사전 점검을 시작해 진행 파일과 자원 배정을 확인한다. `sweeps/termination-parallel-30m-20261114-172332`, 2026-11-14 17:29:55 KST 시작. 첫 AProVE 결과 2행과 지정 CPU 상속 확인.
- [ ] 사전 점검 통과 후 자동 본 측정 전환. 실제 상태를 기록하며 완료하지 않은 단계는 완료라고 보고하지 않는다.

## Review Focus

1. 시작 직후 affinity 설정·검사 경쟁과 SMT 교차 배정.
2. 표본 메모리 감시를 강제 제한이라고 잘못 표시하는 문제.
3. 감독자 종료 후 남은 solver와 다른 작업을 잘못 종료하는 문제.
4. 재개로 마감이 연장되거나 다른 설정의 결과가 재사용되는 문제.
5. 부분 행·미측정·사전 점검 실패가 완료로 표시되는 문제.

## 근거

로컬 CLI termination_command.ml/termination_results.ml, solver.ml 및 기존 termination_monitor.py를 읽고 현재 서버의 /sys 및 /proc에서 topology·메모리·권한을 확인했다.

- [CPU affinity 상속](https://man7.org/linux/man-pages/man2/sched_setaffinity.2.html)
- [Linux cgroup 메모리 지표](https://docs.kernel.org/admin-guide/cgroup-v2.html)
- [Java ActiveProcessorCount](https://docs.oracle.com/en/java/javase/25/docs/specs/man/java.html)
