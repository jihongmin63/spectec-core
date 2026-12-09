0-aux / 3-operations 사전 수동 원문 조사
=====================================

범위와 상태
-----------
역사 원본 commit: 8b5bb4d5b965340b2e7b9b9ee3c749b2292ac586.
고정 source-map/source-map.json이 가리키는 0-aux/* 및 3-operations/*의
108 function roots를 원문 선언 81개로 묶어, 선언과 모든 clause 277개를
직접 읽었다. specialization을 포함한 root별 clause coverage는 316개이다.
준비 단계 renamed 35, sanitize 6, direct 67 roots이며 이 범위에 empty root는 없다.

이는 해당 부분집합의 사전 source review이다. 최종 solver 결과를 읽어 대상을
선별하지 않았다. 이미 알려진 두 메커니즘은 배경 지식으로 사용했다.
전체 650 roots의 조사나 최종 noYES+MAYBE 집합의 전수조사 완료를 뜻하지 않는다.
새로운 solver/translator/interpreter 또는 finite-witness 탐색은 실행하지 않았다.
새로 확정한 종료성 결함 0, 합류성 결함 0이다. 이 0은 '결함이 없다'는 증명이 아니다.

직접 관찰
---------
1. 문자열 반복 제거의 진행 실패는 기존 empty-pattern 메커니즘이다.
   0-aux/0.0-stdlib.spectec:117–122 / 126–131에서 recursive call은
   strip 결과를 다시 받는다. pattern이 비어 있으면 starts_with/ends_with는 true이고
   제거할 길이가 0이라 ("x", "")가 같은 인수의 호출로 돌아간다.
   prefix와 suffix는 같은 진행 실패의 두 사례이며 신규 메커니즘으로 세지 않는다.
   알려진 finite TRS/native 증인의 증거 범위는 ../claim-evidence-review/ledger.txt를 따른다.

2. 17개 원문 연산 함수가 $bitstr_to_int를 직접 호출한다.
   un_minus, bin_plus, bin_satplus, bin_minus, bin_satminus, bin_mul,
   bin_shl, bin_shr, bin_le, bin_ge, bin_lt, bin_gt,
   bin_band, bin_bxor, bin_bor, bin_concat, cast_int이다.
   이 수는 문법상 직접 호출 함수 수이며, 새 결함 수나 P4 도달성 증인 수가 아니다.
   3-operations:100–103의 W addition은 기존 bit<0> full-P4 증인과 연결된다.
   bit access 네 함수는 2-static-runtime/2.1.2-value-aux.spectec:36,43–46의
   signed int/nat conversion을 거쳐 decoder에 의존한다.
   cast 계열의 간접 경로는 전달 값의 종류를 구분했다. 예컨대 default의
   cast_int(typeIR,D 0) 호출을 S decoder 경로라고 간주하지 않았다.
   이 로컬 버전의 bin_div/bin_mod는 D×D 한 절뿐이며 decoder 호출이 없다.

3. 직접 자기 호출이 있는 원문 선언은 20개이다.
   strict list-tail 진행: concat_text, join_text, exists_, forall_, filter_, cast_to_enum'.
   nat 감소: init_, repeat_. 고정 상한까지 index 증가: replace_text',
   replace_text_except', contains'. strip 두 함수의 빈 패턴은 앞의 기존 반례이다.
   bin_shl/bin_shr의 직접 재귀는 오른쪽 D operand를 W/S constructor로 한 번 바꾸는
   단계 진행이다. bin_eq는 strict subvalue를 비교한다.
   default, cast_bool, sizeof_minSizeInBits', sizeof_maxSizeInBits'는 strict subtype에
   재귀한다. cast_op↔helper의 상호 호출은 개별 helper의 하위 타입/값 진행과 함께
   읽었으며, dispatch 단계만으로 종료성 증명을 주장하지 않았다.
   이러한 감소 관찰은 호출하는 builtin/하위 연산의 종료성과 유한 올바른 입력을
   전제로 한다. 번역 후 helper 전체나 임의 unsorted TRS term의 종료성 증명이 아니다.

4. 중첩 검토는 원문 clause의 head 형태와 guard를 읽은 관찰이다.
   true/false, eps/cons, D/W/S, type/value constructor, operator token,
   <0/>=0 및 >0/<=0, present/eps lookup 분기를 각 note에 기록했다.
   starts_with/ends_with의 otherwise와 cast_enum fallback의 subtype 제외 guard도
   기록했다. guard의 모든 계산이 종료하거나 번역된 CTRS가 confluent하다는 증명은
   수행하지 않았다. 비합류를 입증하는 finite peak/witness는 새로 발견하지 않았다.

기능·부분성 메모
---------------
functional-notes.txt에 별도로 정리했다. PR 287 unsigned negation 기능 문제는
기존 종료성 메커니즘 집계에서 제외한다. 그 외 signed-right-shift count,
record field pairing, text 치환 길이, size/8 경계 등은 소스상 관찰·검토 후보이며
요구사항/실행 결과 증인 없이 새 기능 오류나 종료성·합류성 결함으로 확정하지 않는다.
지원되지 않는 입력에 clause가 없는 경우도 비종료와 구분한다.

파일
----
- manual-notes.tsv: 사람이 직접 작성한 81개 원문별 관찰. 자동 의미 분석 결과가 아니다.
- review.txt / review.json: 선언·모든 clause 위치, source SHA, root 목록을 붙인 전체 노트.
- coverage.tsv: 108 root 각각의 note ID, 선언/모든 clause 위치 및 mapping class.
- source-excerpts.txt: source-map 좌표의 원문 행을 그대로 인용한 읽기 보조 자료.
  끝 좌표의 column은 source-map에 보존되며 excerpt는 편의상 해당 전체 행을 포함한다.
- assemble_review.py: 위 수동 노트에 고정 source-map을 결합하는 경량 bookkeeping.
  named_calls_textual_index는 이름 토큰 목록이며 argument-sensitive call graph가 아니다.
- protected-before.json / protected-after.json: 읽은 고정 입력과 기존 실행파일 11개의 SHA.
- verification.json: 108/81/277/316 coverage와 535개 구조·해시 검증의 결과.
- artifact-hashes.json: 최종 review 산출물 해시.

재확인 명령 (solver 없음)
------------------------
TZ=Asia/Seoul taskset -c 14,15,30,31 python3 \
  docs/research/2026-12-08-pre-fix-termination/source-review-aux-operations/assemble_review.py

모든 명령은 CPU 14,15,30,31에서 실행했다. 시간 기록은 KST이다.
이번 작업의 쓰기는 이 새 디렉터리에만 한정했다. 기존 source-map, claim ledger,
원문 6개 및 main/export/witness 기존 실행파일의 보호 해시는 전후 동일하다.
전체 repository나 측정 중인 외부 파일을 동결·검증했다는 주장은 하지 않는다.
