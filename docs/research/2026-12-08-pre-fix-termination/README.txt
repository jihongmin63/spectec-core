수정 전 P4 전체 명세의 종료성 재측정

상태: 복원·증인 검증·650개 정의 입력 생성 완료. 사전 측정 중.
본 측정 완료나 최초 발견 환경 복원을 뜻하지 않는다. 진행은 progress.txt 및
../../../sweeps/termination-pre-fix-20261208/의 STATUS.txt를 확인한다.
이하 BASE는 /root/spectec-core/sweeps/termination-pre-fix-20261208이다.
모든 사람이 작성하는 시각은 KST. GitHub API 원본의 UTC 필드는 그대로 보존한다.

1. 버전 선정과 범위

작업 시작 branch rewrite_paper, HEAD 569018731c6a22919237baf57bbfb4f460816421.
기존 변경은 initial-state.json/initial-working-tree.patch에 기록했다.
checkout, branch, worktree, commit 없이 git archive로 별도 디렉터리에 추출했다.

수정 전: 8b5bb4d5b965340b2e7b9b9ee3c749b2292ac586
  BASE/candidate-8b5bb4d5 (디렉터리명은 최초 조사 시 이름을 유지)
decoder 수정: 442054eeb388b11554173f4f23a9f43db15aa92f
strip 수정: 87ec9d376ae74dd23e4cc79ac8f407e92c16a768
  BASE/fixed-87ec9d37

8b5bb4d5에는 두 종료성 결함이 모두 있다. 79개 .spectec 파일 전체를 해석하고,
각 역사 소스의 원래 OCaml 실행기를 다시 빌드했다. 추출한 정의 몇 개를 현재
실행기에 올린 12월6일 재현보다 범위가 넓다. 그러나 당시 실행 머신·도구 체인을
복원한 것은 아니며, 8월 최초 발견에 쓰인 정확한 명세 커밋도 아직 확정하지 못했다.
8b5bb4d5의 로컬 커밋 시각은 2026-09-04 13:28:11 KST로, PR287의 공개 보고·병합
이후다. 두 결함이 남아 있는 로컬 수정 전 스냅샷이지, 최초 보고 전 스냅샷이라는
뜻은 아니다. 공개 보고와 로컬 이력의 시각을 분리한다.

source-integrity.json은 각 아카이브 원본 2,804파일의 Git blob과 SHA-256을
기록한다. 원본 파일 변경은 0개다. replay_witness/와 replay_export/는 재현용으로
추가한 별도 harness다. 빌드 환경은 opam spectecx, OCaml 5.1.1, dune 3.24.0이며
opam-packages.txt에 패키지 버전을 보존한다.

기존 수정 후 1,020정의×6도구 결과 paper/data/2026-12-06-134552/는 보존한다.
새 명세의 정의는 650개(함수498, 관계152), 검사는 3,900개다. 두 빈 슬라이스
$init_objectState, ExternFunctionCall_eval_lctk도 DEGENERATE 행으로 설명한다.
명세 버전·정의 수·번역기가 다른 두 측정을 합치거나 동일 모집단으로 비교하지 않는다.

2. 원명세와 builtin의 반복 증인

빈 패턴:
  $strip_prefix_rec("x", "") → $strip_prefix_rec("x", "")
  $strip_suffix_rec("x", "") → $strip_suffix_rec("x", "")
  0-aux/0.0-stdlib.spectec의 가드는 참이고, native strip 연산은 "x"를 그대로
  반환한다. 수정 전 두 번째 동일 호출을 관측하고 중단한다. 수정 후 둘 다 "x".
  이 함수들에 대한 직접 호출 증인이다. 해당 버전의 P4 프로그램에서 도달한다고
  주장하지 않는다. 비어 있지 않은 패턴("x", "x")은 전후 모두 빈 문자열을 반환한다.

폭 0:
  bitstr_to_int'(0, 0) → bitstr_to_int'(0, -1) → bitstr_to_int'(0, 0)
  targets/p4/builtins/numerics.ml의 정수 나눗셈에서 2^0 / 2 = 0이다.
  0은 n >= 0 분기로 -1이 되고, -1은 n < 0 분기로 0이 된다.
  수정 후 width <= 0 가드가 0을 반환한다. 폭1·값1과 폭4·값15 대조는 전후 -1.
  source IL의 일반 나눗셈 연산과 이 native 정수 나눗셈을 혼동하지 않는다.

BASE/witnesses/probes/는 전체 명세에 호출만 추가하는 ReplayProbe들이다.
명세 정의를 대체하지 않는다. replay_witness/main.ml은 원래 interpreter와 P4
builtin registry를 사용하며, decoder만 동일 원본 함수에 호출 기록과 동일 상태
재진입 중단을 넣은 observed_numerics.ml로 연결한다. strip은 instrumentation
Func_enter/Func_exit를 관측한다. 10이라는 종료 코드는 관측 중단이다.

최종 bounded 재현: BASE/witnesses/bounded-20261208-174724/results.json
14개 증인/대조의 종료 코드와 결과를 run_witnesses.py가 검증했다.
bounded-final/ 및 다른 초기 탐색 로그는 최종 결과와 합치지 않는다.

추가로 원래 실행기를 수정하지 않은 전체 P4 typecheck도 실행했다:
  const bit<0> A = 0;
  const bit<0> B = A + A;
수정 전 $bin_plus → $bitstr_to_int(0,0) 진입 뒤 12초 외부 제한으로 중단했고,
수정 후 0.164초에 성공했다. full-p4-replays.json과 *.trace/stdout/stderr 참조.
12초 제한은 보조 관측일 뿐이다. 비종료 주장은 위의 유한 순환 경로와 함수 본문에
근거한다. solver TIMEOUT/MAYBE도 결함의 증거로 사용하지 않는다.

3. 분석 builtin과 측정 입력

native decoder만 과거 버전으로 바꾸거나, 과거 .spectec 파일에 최신 분석 builtin을
쓰면 실험 의미가 달라진다. 따라서 번역·분석 정규화·builtin·unravel은 모두
8b5bb4d5 원본 라이브러리를 사용했다. translate/builtin.ml의 세 분기와 structural
산술이 위의 0→-1→0을 구현하는지 실제 export TRS에서 확인했다.

BASE/witnesses/*-before-trs-replay.json에는 다음 원항 복귀 경로가 있다:
  strip_prefix_rec: 33단계, strip_suffix_rec: 76단계, bitstr_to_int: 91단계.
각 단계는 파일 규칙 번호·부분항 위치·전후 항을 보존하며 replay_trs.py가 재적용하여
검증했다. 산술이나 builtin을 외부 함수로 계산하는 shortcut은 없다.
수정 후 decoder의 0 반환은 7단계 경로로 확인했다.

embed_cycles.py는 위 순환을 실제 전수 입력에 다시 적용했다. decoder 포함
152개 슬라이스와 prefix/suffix 각1개에서 모든 단계와 원항 복귀를 검증했다.
BASE/witnesses/full-input-cycle-embeddings.json에는 입력 해시, 증인 template
해시, helper 번호 대응, 실제 적용 규칙 번호가 있다. 슬라이스 전체 TRS의
비종료를 보여 주며, 152개 지정 진입점 각각에서 도달한다는 뜻은 아니다.
이 결과로 여섯 solver의 결과 행을 채우거나 덮어쓰지 않는다.

제한: 수정 후 strip의 역사 분석 인코딩에는 isStuckHead가 중첩된 guard가 있으며,
현재 leftmost-innermost replay는 반환 경로를 찾지 못했다. 해당 after-trs-replay.json에 기록했다. native
수정의 정상 반환과 분석 TRS의 정상 반환을 구분한다. 이것을 새 원명세 종료성·
합류성 결함으로 세거나 분석/원명세의 완전한 의미 대응 근거로 사용하지 않는다.
Maude 실행용 native delegation의 의미도 여기서 검증한 OCaml/structural 의미와
동일하다고 일반화하지 않는다.

replay_export/export_main.ml은 전체 spec을 한 번 번역하고 650개 dependency
closure를 순회한다. 동일한 historical Unravel.unconditional_rules 결과를
현재 HEAD의 byte-identical Trs_input formatter로 네 문법에 출력한다:
  AProVE raw .trs; NaTT .xml; NaTT++/MINT .ari; MU-TERM/NTI renamed .trs.
형식 변환은 변수·함수의 일관된 이름 변경과 문법 직렬화만 한다.
2,600파일, 2,517,858,168bytes. 650개 root/CTRS 크기는 원래 CLI와 전수 일치하고
네 형식의 규칙 수를 전수 검사했다. 두 작은 슬라이스의 raw TRS는 원래 CLI 출력과
byte 단위로 일치한다. replay_export/{full-verification,final-verification,
exporter-identity}.json과 artifact-sha256.tsv 참조.
verify_formats.py는650개×4형식의 규칙 목록 전체를 독립 파싱한 뒤, 전역 함수
기호의 일대일 대응과 규칙별 변수의 일대일 대응 아래 항 구조가 같음을 검증했다.
그 결과는 BASE/format-equivalence.json이다.
BASE/inputs.json은 모든 (정의,도구)의 절대 입력 경로·SHA-256·크기를 기록한다.

source-map/은 650개 root 전체를 원래 EL/IL 선언과 절 위치에 연결한다.
578개 원문 symbol, 2,438개 준비된 절 occurrence가 대응한다. specialization이
원문을 공유하므로 occurrence 수는 서로 다른 절이나 결함의 수가 아니다.
원문 79파일의 Git blob 및 SHA-256, 650개 root 순서, 모든 절 위치 대응을
검증했다. 이 자료는 후속 source 조사 입력이며 수동 전수 진단을 완료했다는
뜻은 아니다. 추가 replay_audit 하네스는 고정된 실행기 세 개를 변경하지 않았다.

4. 측정 계약과 기록

6 공용 CPU 슬롯, 동시에 AProVE는 1개, solver wall budget 검사당1,800초.
슬롯당 물리코어2개와 그 SMT 형제(논리CPU4개)를 동일하게 배정한다.
[[0,1,16,17],[2,3,18,19],[4,5,20,21],
 [8,9,24,25],[10,11,26,27],[12,13,28,29]]
외부 supervisor 제한은2,400초; solver의1,800초 예산을 늘리지 않는다.
전체 deadline은 없다. 기존 완료 결과를 가져오지 않고 새3,900행을 측정한다.

사전 실행은 BASE/preflight/pilot-small/ 및 pilot-moderate/에 분리한다.
첫 small은 6/6 YES였다. moderate는 드라이버 독립 검토에서 발견한 긴 로그 줄
판정 경계 소실 및 실행 중 metadata 검증 누락 때문에18:03KST에 중단했다.
이전 pilot 사본/로그는 보존하며, 수정 드라이버로 새 디렉터리에서 재실행한다.
수정 후 pilot-revised-v2는 간단한 함수, 빈 패턴 순환의 strip_prefix_rec,
최대 규모 Program_ok를 포함하는3정의×6도구 검사다.
사전 결과를 본 결과로 재사용하지 않는다. 각 run의 manifest.json/config.json은
전체 역사 원본·빌드 실행기·formatter·모든 생성입력·검사기 배포본·Java runtime·
공유라이브러리·driver·옵션의 SHA-256을 고정한다. 실행 전 전부 검증하고, 각
attempt에서 해당 입력과 solver executable을 다시 검증한다.

BASE/tools/에는 여섯 배포본과 z3, runtime/java/에는 JDK25.0.3을 복사했다.
JDK_JAVA_OPTIONS=-XX:ActiveProcessorCount=4는 기존 측정과 같다.
AProVE의 선택적 yices 부재 진단은 원시 로그에 보존하며, pilot 도중 설치하거나
도구 옵션을 바꾸지 않는다. 도구 버전은 이름보다 배포본/실행파일 해시를 우선한다.

메모리 여유에 따라 작업을 배치하며 cgroup12GiB, host8GiB를 남긴다.
disk30GiB 미만이면 투입 대기,10GiB 미만이면 소유 작업을 취소 후 재대기한다.
INFRA_ERROR/RESOURCE_LIMIT/HARNESS_TIMEOUT은 solver 판정과 별도다.
동일 설정 인프라 재시도3회(최초포함4시도), 각 attempt 원시로그 보존.
BASE/driver/README.txt와 validation.json에 드라이버 계약/테스트를 기록했다.
원래 sweeps/termination_*.py의 기존 미커밋 변경은 건드리지 않았다.

동시에 다른 세션의 confluence 측정이 CPU6,7,22,23에서 실행되며 ROCQ 작업도
관측됐다. 해당 프로세스를 종료하거나 변경하지 않는다. 공유 머신의 다른 부하와
메모리 상황은 자원 로그에 남긴다. 초기 CPU32,host121GiB,cgroup96GiB,disk약1.45TiB.
초기 전체 ETA는 기존10일9시간×650/1020 ≈6.6일인 단순 규모 환산이다.
난도와 버전이 달라 확정 ETA가 아니며, 충분한 초기 측정 뒤 갱신한다.

5. 보고 이력과 논문 기준

upstream-status.json 및 pr-287/292/293.json: 2026-12-08 17:37 KST 재확인.
https://github.com/kaist-plrg/p4-spectec/pull/287 — 병합(폭0 decoder 관련).
https://github.com/kaist-plrg/p4-spectec/pull/292 — 미병합 종료(빈 패턴 guard).
https://github.com/kaist-plrg/p4-spectec/pull/293 — 미병합 공개(동일 strip guard 패치).
292/293은 같은 head commit과 같은 단일 패치다. 패치 후 stdlib Git blob은
로컬87ec9d37과 동일하다. report-linkage/에 API 원본과 전후 대조를 보존한다.
PR287의 다른 기능 수정은 종료성 결함 수에 포함하지 않는다.

현재 확립한 결함은 두 메커니즘(빈 패턴의 두 helper, 폭0 native decoder)이다.
이 재측정에서 새 합류성 결함을 확립했다는 주장은 없다. 전체 결과가 나오면
“여섯 도구 중 YES 없음·MAYBE 하나 이상” 집합을 다시 계산하여 전수 조사하고,
NO는 source-feasible witness를 따로 검증한다. 과대근사의 NO만으로 원명세
비종료를 결론내리지 않는다. 증명 난도 설명은 Discussion에 유지한다.

audit_run.py는 완료된 run의 기대 행렬, 최종 행과 선택된 attempt의 일치,
모든 attempt의 종료 분류, manifest와 원시 stdout/stderr 해시를 검증하고
no_yes_with_maybe/any_no/known_cycle_with_yes 집합을 별도로 출력한다.
pilot-small의 6행으로 동작을 확인했으며, 본 측정 완료 후에는 새 출력 디렉터리에서
전체 결과를 감사한다. 집합 추출과 수동 source 진단은 별도 단계다.

본 측정 완료·전수 조사·§4.4/측정 설명 갱신·논문 빌드는 아직 남아 있다.

6. 본 측정 시작 — 2026-12-08 19:03 KST

pilot-revised-v2는18:56:10 KST에18/18 완료했다. 18:59 독립 감사에서
18개 시도와8,690개 파일 해시, 판정 header/최종 행이 일치했다.
최대 관측 RSS: AProVE25.04GiB, NaTT++17.05GiB. 외부 인프라/자원 중단0.
AProVE strip_prefix_rec는 내부 Java heap 부족 등을 기록한 뒤 MAYBE였다.
이는 solver 내부 실패 기록이며 외부 인프라 중단이나 비종료 증거가 아니다.
자세한 제약과 NTI graph-cap 진단은 main-preflight-assessment.json에 기록했다.

본 측정 manifest SHA-256:
ebf43d0e4207a5212ac51cb1bfd087f40f4becb52d87e16d27331fa7373136d7
총8,695개 파일을 고정했다. config SHA-256:
cc7ede1fe1f24d93fbf11f3b753f457a7f2b2f81e1770f42f92d79509d409b7e

첫 launcher가 관측 CPU4개 affinity를 상속하여 전체 topology 검사에서
solver 실행 전에 실패했다(19:01:57). launch-failure-1.json과 원시 stderr를
보존했다. 설정/manifest 변경 없이 전체 CPU를 읽을 수 있게 launcher만
바로잡아19:03:07 시작했다. run-started.json이 실제 supervisor PID3327869를
고정하며, launch-attempt-2.json과 supervisor-attempt-2.{stdout,stderr}가
현재 실행 기록이다. 초기 launch.json은 실패한 시작 시도 기록으로 유지한다.

BASE/progress.json, STATUS.txt, results.tsv는 실행 중 진행 자료이며
resource-observations.jsonl에30초 간격의 공유 자원/작업 상태를 추가한다.
모든 시도는 tools/<tool>/jobs/<index>/attempt-*/에 남긴다.
본 측정 시작은 결과 완성/최종 전수조사/논문 갱신 완료를 뜻하지 않는다.
