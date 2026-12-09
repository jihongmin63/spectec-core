Expr_inst range/offset — 독립 검증 증거, 원명세 결함 분류는 부모 검토 대기

확인된 결과
1. 고정 역사 실행기 replay_witness/main.exe + 수정 없는 전체 P4 79명세에 call-only
   ReplayProbe만 추가했다. bitacc_range_op(8 W 171,D 3,D 1)은 3 w 5,
   bitacc_offset_op(8 W 171,D 3,D 1)은 1 w 1을 실제 반환했다. 각 약 0.15초였다.
2. 실제 empty_instContext/empty_store 값을 실행기로 구했다. first-match-v3는 해당
   값과 typed IR를 사용해 기존 Expr_inst에 호출했고, 원래 첫 성공 규칙 결과 3 w 5를 반환했다.
   shared-premises는 원래 세 literal Expr_inst 호출을 순서대로 수행했고,
   같은 empty store와 8 w 171 / d 3 / d 1을 반환한 뒤 두 helper 결과를 함께 계산했다.
3. 고정 Expr_inst TRS 6202규칙을 전부 읽어 동일 ground 시작항에서 두 합법적 root step을
   선택했다. range 원파일5653행 경로는 3254단계, offset5658행 경로는 2126단계이며,
   각각 (empty_store,3 W 5)와 (empty_store,1 W 1)을 반환한다. gensym state는 동일하다.
   두 최종항은 모든 위치에서 6202규칙 어느 것으로도 다시 줄어들지 않는 서로 다른 정상형이다.
   따라서 고정된 순서 없는 TRS에 실제 non-joinable ground peak가 존재한다.
   전체 TRS의 전역 종료성, 또는 기본 interpreter의 비결정적 실행을 뜻하지 않는다.

원문과 ground 입력 대응
source commit: 8b5bb4d5b965340b2e7b9b9ee3c749b2292ac586.
7.04-inst-expression.spectec:250–255와257–262는 같은 ':' slice head이다.
둘 다 같은 순서의 세 Expr_inst premise만 있으며 otherwise가 없다.
source-validity는 call-only first-match-v3/shared-premises의 전체 명세 elaboration과
평가 성공으로 확인했다. 이것은 SpecTec 메타타입에 맞는 값이라는 뜻이며, 전체 P4 프로그램을
typecheck하여 동일 typed IR를 산출하는 증인은 아직 없다.
base의 타입 note는 BIT<8> CTK, 두 bound는 INT CTK, 결과 note는 BIT<3> CTK이다.
ground-input.json의 context는 source empty_instContext와 같은 순서로
PATH=nil, GLOBAL/BLOCK의 모든 map=empty, LOCAL.TYPE=empty, LOCAL.FRAMES=[empty]이다.
empty map은 variant_set_lbrace___rbrace_1(nil), store도 같은 empty map이다.
숫자는 고정 proof surface의 bzero/bone/bd0/bd1과 int_pos로 부호화했다.
gensym state는 원 translate/gensym.ml:68–70의 FRESH를 chr 목록으로 부호화했다.
원 TRS의 field projection 행과 constructor 이름 대응은 ground-encoding-evidence.txt에 있다.

재생 방법과 검증
replay_candidate.py는 원 TRS 파일을 수정하거나 규칙을 제거하지 않는다. 양 초기 root step은
각각 원본5653/5658행의 match이다. 이후 leftmost-innermost의 첫 매칭 규칙을 택하되
매번 전체 원 규칙 집합을 그대로 사용한다. 산술이나 builtin을 Python 계산으로 대체하지 않았다.
각 step은 원 rule 번호, source 행, 위치, ground 치환, 이전항, 다음항을 담는다.
기존 고정 replay_trs.py의 replay로 전체 경로를 재검증했다. 별도 verify_evidence.py는
치환 기록, source 행, groundness, 정상형, literal 결과 decode 및 store/state 보존도 확인한다.
3254+2126=5380개의 실제 rewrite step이 검증됐다. verification.json: 10896 checks passed.
보호한89파일(명세79개, 기존 실행기3개 포함)의 SHA 불변. solver0, 새build0, after환경실행0.
실행은 모두 TZ=Asia/Seoul, taskset -c14,15,30,31을 사용했다.

원문 의미 계약과 실행기 차이
semantics-assessment.txt는 저자 원논문 및 로컬 API/구현을 대조한다. 저자 논문은 여러 규칙의
동시 적용을 determinism 검사 대상으로 삼고, 기본 first-applicable 실행을 성능용으로 설명한다.
고정8b5의 replay_witness와 공개 eval_il API에는 -det/모든 성공 규칙 검사 옵션이 없다.
실제 코드도 Common.Attempt.choice에서 첫 Ok를 반환한다. 이를 지원하는 것처럼 실행하지 않았다.
새 harness나 바이너리를 만들거나 기존 규칙을 삭제/패치/필터링해 둘째 source branch를 강제하지 않았다.
이 증거는 source determinism 문제 후보를 강화하지만, 원명세 결함 확정·분류·논문 집계는 부모 검토 대기이다.

실제 역사 수정
835b20fd96dbeef584710e9236ab303cd139a0b4에서 offset ':'를 '+:'로 수정했다.
AuthorDate=2026-11-04T21:43:39+09:00, CommitDate=2026-11-06T00:30:45+09:00이다.
fix-parent479cd5edb1ffec18e420467745cd53c3b3cfe88f의 해당 파일은 후보8b5의 파일과
같은 git blob2bd2ddf07c261fd7f172c7895db71c65f99e5a85이다. 실제 after는
blob02d7b8b6a55a5a4774d533ab249cfe81b83f181f이다. 패치에는 다른 실제 수정도 있으므로
단일문자 합성 after로 처리하지 않았다. actual-fix.patch, fix-commit.txt, fix-provenance.json,
세 *-7.04-inst-expression.spectec.txt가 원시 증거다. 커밋 메시지의 upstream89a37425ebfe
참조는 메시지 증거로 보존했고 해당 upstream commit을 별도로 remote 검증하지 않았다.
수정 후 전체 환경을 추출·빌드·실행하지 않았으며, exact first discovery commit도 주장하지 않는다.

파일
native-results.json + *.command.json: 실행기 argv/입력SHA/KST/상한/exit.
range/offset/empty-context-store/first-match-v3/shared-premises.spectec 및 stdout/stderr: 성공 probe.
first-match.spectec와first-match-v2.spectec 및 실패 로그: inline 문법 elaboration 실패 기록.
두 실패는 입력 구성 시도이며 원명세 종료성 또는 합류성 결과가 아니다. 이후 v3만 canonical이다.
ground-input.json, range-trs-replay.json, offset-trs-replay.json, trs-summary.json: 실제 ground fork.
source-contract-evidence.txt, det-support.json: 로컬 의미/API 증거.
paper-fetch.json, p4-spectec-arxiv-2608.00639v1.html, paper-*-section.html,
paper-short-quote.txt: 저자 원문·조회KST·SHA·11단어 인용.
artifact-hashes.json: 최종 생성물 SHA 목록(자기 자신 제외).

독립 검증 명령(재생 solver 없음)
TZ=Asia/Seoul taskset -c 14,15,30,31 python3 docs/research/2026-12-08-pre-fix-termination/inst-range-offset-candidate/verify_evidence.py
