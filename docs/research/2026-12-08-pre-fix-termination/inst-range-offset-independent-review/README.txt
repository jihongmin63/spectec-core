Expr_inst range/offset 독립 검토 — 고정 TRS 비합류와 선언적 관계의 출력 유일성 위반

결과
2026-12-08 19:30:13 KST, 후보 재생 코드와 공용 replay_trs.py를 가져오지 않는 별도
Python 구현으로 실제 6202규칙과 5380단계를 모두 검증했다. range 경로 3254단계의
결과는 (empty_store, 3 W 5), offset 경로 2126단계의 결과는 (empty_store, 1 W 1)이다.
두 결과는 동일한 FRESH 상태를 보존하며 각각 모든 하위 위치에서 6202규칙 전부와
대조해 정상형임을 확인했다. 동일 ground 시작항에서 나온 서로 다른 정상형이므로
이 고정된 순서 없는 TRS에는 non-joinable ground peak가 있다. 전역 종료성을
가정하거나 solver 판정을 이용하지 않는 유한 증거다. 경로를 무효화하는 오류는 찾지 못했다.

원문 Expr_inst가 정의하는 선언적 관계에는 같은 메타타입 입력에 대해 두 출력이
성립한다. 이 한정된 의미에서 출력 유일성 위반/비결정성이 입증된다. 실행기의
비결정적 실행이나 일반적인 “원문 비합류”로 표현하지 않는다. 해당 입력을 만드는
완전한 P4 프로그램과 타입검사 경로는 아직 없으므로 그 도달 가능성도 주장하지 않는다.

고정 입력 및 검사 범위
원문 archive: sweeps/termination-pre-fix-20261208/candidate-8b5bb4d5/spectec/
원문 commit: 8b5bb4d5b965340b2e7b9b9ee3c749b2292ac586
본 측정 manifest SHA256:
  ebf43d0e4207a5212ac51cb1bfd087f40f4becb52d87e16d27331fa7373136d7
Expr_inst 실제 AProVE 입력:
  sweeps/termination-pre-fix-20261208/inputs/root-9c3d00340c9849d1810deafe2777d72f.trs
입력 SHA256:
  6c798a4131d11eb4e30d6b29d88c2b9eeaeee2c867aca1d53c356fd0cb84039f
입력은 inputs.json의 Expr_inst/aprove 기록과 본 측정 manifest 양쪽에서 정확히 일치한다.
원문/구현 근거 14파일 역시 manifest SHA와 대조했다. 관련 원문 발췌와 실제 행 번호는
source-evidence.json에 보존했다. 후보 probe/명령/출력 및 두 trace를 포함한 28개 참조
파일은 검토 전후 SHA가 같다. 기존 후보 및 본 측정 파일은 수정하지 않았다.

입력의 원문 대응
p=GLOBAL, IC=empty_instContext, STO_0=empty_store이다.
base=(8 W 171)#(BIT<8> CTK), second=(D 3)#(INT CTK), third=(D 1)#(INT CTK),
e=(base [second : third])#(BIT<3> CTK)로 둔다.
7.03-inst-relation.spectec:5–10은 Expr_inst를 관계로 선언하며 앞의 네 값이 입력이다.
4.0-ir-syntax.spectec:136–138,189–194에서 ':' slice와 expression note는 실제 메타타입
생성자다. CTK와 GLOBAL도 각 원문 열거형 값이다. 7.02-inst-context.spectec:43–64의
빈 컨텍스트는 PATH=[], GLOBAL/BLOCK 모든 map={}, LOCAL.TYPE={}, FRAMES=[{}]이다.
7.01.2-dynamic-store.spectec:11–14는 빈 store를 빈 map으로 정의한다. 이 구조를
별도 Python 코드로 직접 구성한 ground term이 후보의 ground-input.json과 정확히 같다.
숫자는 실제 TRS bzero/bone/bd0/bd1 및 int_pos로, 상태는 gensym.ml:68–70의 FRESH를
chr 목록으로 부호화했다. 실제 원 규칙으로 type/subtype guard까지 모두 줄어든다.

후보의 first-match-v3/shared-premises probe는 전체 79개 명세와 함께 elaboration에
성공한 기록이고, 앞의 typed IR와 컨텍스트를 그대로 전달했다. 기록된 probe SHA,
명령의 probe 경로, exit=0, stdout 성공 표시/결과, 빈 stderr를 확인했다. 이번 검토에서
실행기를 재실행하지는 않았다. 이 검사는 입력이 SpecTec 메타타입의 값이라는 근거다.
BIT<3>/CTK note를 원 P4 타입검사기가 실제로 만들었다는 증거로 확대하지 않는다.

두 원문 유한 도출
7.04-inst-expression.spectec:22–23의 integerLiteral 규칙은 전제가 없으며 literal을
그대로 반환하고 store를 보존한다. 따라서 다음 세 전제가 각각 직접 성립한다.
  P1: GLOBAL IC STO_0 |- base   : STO_0 (8 W 171)
  P2: GLOBAL IC STO_0 |- second : STO_0 (D 3)
  P3: GLOBAL IC STO_0 |- third  : STO_0 (D 1)
range 규칙 250–255행과 offset 규칙 257–262행의 입력 head는 동일한 ':' slice이고,
전제는 이름 hi/lo와 l/w를 바꾼 바로 P1,P2,P3뿐이다. otherwise나 추가 배제 전제가 없다.
둘 다 STO_1=STO_2=STO_3=STO_0이다. offset의 입력이 '+:'라고 해석해서는 안 된다.

range의 모든 helper 전제(3-operations.spectec:864–869):
  int_of_integerValue(8 W 171)=171, int_of_integerValue(D 3)=3,
  int_of_integerValue(D 1)=1, width=3+1-1=3,
  bitacc(171,3,1)=(171 >> 1) & (2^3-1)=5.
따라서 range 결론은 (STO_0,3 W 5)이다.
offset의 모든 helper 전제(같은 파일:879–884):
  int_of_integerValue(8 W 171)=171, int_of_integerValue(D 3)=3,
  nat_of_integerValue(D 1)=1, high=3+1-1=3,
  bitacc(171,3,3)=(171 >> 3) & (2^1-1)=1.
따라서 offset 결론은 (STO_0,1 W 1)이다.
int_of/nat_of 근거는 2.1.2-value-aux.spectec:35–46, builtin bitacc의 경계검사/shift/mask는
numerics.ml:100–112이다. 두 호출 모두 low>=0, high>=low를 만족하며, 171은 8비트 범위다.
W와 D 입력은 bitstr_to_int를 호출하지 않는다. 기존 replay_witness의 bitstr_to_int 관측용
대체는 이 도출의 산술 결과에 관여하지 않는다. 두 bitacc_* helper 자체는 각각 한 clause다.

원 TRS와 유한 경로의 연결
처음 ground root에 매칭되는 규칙을 6202개 전부 검사하면 정확히 원파일5653행(range)과
5658행(offset) 두 개다. record의 rule 번호는 각각5651과5656이다(행 번호와 구별).
각 branch에는 원 root와 P1/P2/P3에 해당하는 Expr_inst 호출 총4개만 있다. 네 호출의
cursor/context/store/state와 세 literal 입력을 모두 독립 구성값과 대조했다.
range: u_1993→u_1994→u_1995→u_1996을 거쳐 d_bitacc_range_op(8 W 171,D 3,D 1).
offset: u_1997→u_1998→u_1999→u_2000을 거쳐 d_bitacc_offset_op(8 W 171,D 3,D 1).
이 표기는 helper 인자를 읽기 쉽게 줄인 것이며 실제 완전항/치환은 원 trace에 있다.
각 step의 원규칙 번호, 원파일 행, 위치, 반복변수 일치, 정확한 치환, before/after 연결,
groundness를 검사했다. 산술의 Python 계산으로 TRS rewrite를 대체하지 않았다.
range 최종항57개 위치와 offset54개 위치에서 각각353514/334908회 원규칙 매칭을 검사했다.
첫 step을 최종항으로 위조한 두 반례를 동일 검증기가 모두 거부했다.

관계·함수·실행기의 구별
이 사례의 겹침은 relation Expr_inst의 두 rule에 있다. 원문의 함수 wildcard fallback
전체를 같은 방식의 명세 비결정성으로 분류하는 근거가 아니다. 실제 invoke_func_def는
interp.ml:1236–1287에서 첫 성공 clause를 고르고, 관계의 기본 실행 역시1121–1163에서
원문 순서대로 시도해 common/attempt.ml:37–46의 첫 Ok를 반환한다. 그래서 recorded
first-match-v3의 3 W 5는 첫 rule 선택을 보여주며 두 번째 rule의 적용 불가능성을 뜻하지 않는다.

후보에 보존된 P4-SpecTec 논문 §4.1(5),§4.2는 relation의 inference rules에서 동시 적용과
기본 first-applicable 실행을 구분한다. 함수 fallback의 의미에 대한 일반 규칙으로 넓히지
않는다. 이 독립 검토의 source 판단은 위에 적은 두 관계 도출에 한정한다. 이 archive에서
-det 실행을 했다고 주장하지 않으며, 논문 구현/API와 로컬 archive 전체의 동등성 정리도 없다.

검증 재현 및 산출물
TZ=Asia/Seoul taskset -c 14,15,30,31 python3 -B docs/research/2026-12-08-pre-fix-termination/inst-range-offset-independent-review/test_independent_trs.py
TZ=Asia/Seoul taskset -c 14,15,30,31 python3 -B docs/research/2026-12-08-pre-fix-termination/inst-range-offset-independent-review/verify_candidate.py
두 번째 명령은 이 독립 검토 디렉터리의 verification/input-hashes/source-evidence JSON만
다시 생성한다. 후보 및 실험 고정 파일은 읽기만 한다. 현 보고서는 후속 재실행 전의 고정본이다.
독립 core 테스트는 최초9개 RED(구현 없음) 후9개 GREEN. parser/반복변수/중첩위치/잘못된
위치와 치환/자유 RHS 변수/정상형 누락/위조 trace/비ground 거부를 포함한다.
verification.json은 전체 실제 trace 검증 결과, source-evidence.json은 원문 근거,
input-hashes.json은 참조 입력 해시, artifact-hashes.json은 이 검토 산출물 해시 목록이다.
실행 affinity는14,15,30,31. solver0, build0, 이번 검토의 native interpreter 실행0.
수정 후 환경의 동작, 전체 명세의 종료성/합류성, 최종 noYES+MAYBE 전수진단 완료를 주장하지 않는다.
실제 수정835b20fd의 전체 after 환경/재현은 다른 독립 작업의 범위다.
