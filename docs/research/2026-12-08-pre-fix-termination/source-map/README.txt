650개 종료성 root의 원문 위치 조사 입력

이 자료는 수동 source 진단 결과가 아니다. 역사 명세의 선언·절로 이동하기 위한
조사 입력이며, 종료성 판정·P4 프로그램 도달성·명세 정확성을 주장하지 않는다.

산출물
- roots.tsv: 650개 root 각각의 원래 symbol, 준비된 IL symbol, 변환 분류,
  원문 선언 파일 SHA-256, 선언/식별자 위치, 절 개수. 두 empty root 포함.
- clauses.tsv: root별 원문 절 2,438개 occurrence. 각 절의 파일 SHA-256,
  위치, rule label, 원IL 및 준비된 IL에서 대응하는 절 index.
- source-map.json: 위 매핑의 구조화된 전체 자료와 원래 Common.Source region.
- raw-il-source-map.json: 별도 OCaml 하네스가 출력한 원EL·원IL·준비된 IL 자료.
- source-files.json: 전체 79개 입력 파일의 절대경로, 역사 저장소 경로,
  SHA-256, Git blob SHA-1. 모두 8b5bb4d5 git 객체와 일치함을 검증했다.
- verification.json: 완전성, source region 대응, 원본/실행파일 불변 검증 결과.
- protected-before.json / protected-after.json: 실행 중 pilot manifest가 고정한
  기존 main/export/witness 실행파일 세 개의 작업 전후 SHA-256.
- invocation.json / stdout.log / stderr.log: 새 하네스 실행 정보와 원시 출력.
  stderr의 unknown hint 및 두 missing clauses/rules 경고는 역사 elaborator 출력이다.

방법
1. 실제 역사 commit 8b5bb4d5b965340b2e7b9b9ee3c749b2292ac586의 라이브러리에
   새 replay_audit/source_map.ml만 링크했다. 기존 replay_export, 원본 라이브러리,
   main/witness/export 소스와 실행파일은 수정하지 않았다.
2. 같은 79개 파일을 한 번 parse/elaborate하고 Rewrite.translated_spec으로
   실제 측정 root를 만든 준비 단계(defunctionalize, monomorphize)를 실행했다.
   rewrite_spec, CTRS 생성, solver 실행은 하지 않았다.
3. Rewrite.def_symbols와 동일한 root 순서를 얻고 각 준비된 IL 정의의
   identifier region을 원IL 정의 및 원EL 선언의 identifier region과 대조했다.
   모든 root에 정확히 하나의 원IL 정의와 하나의 원EL 선언이 대응했다.
   원래 symbol은 이 원IL/원EL의 식별자에서 읽었다. 생성된 이름을 regex로
   분해하거나 원래 이름을 추측하지 않았다.
4. 준비된 IL 및 원IL의 모든 clause/rule region이 원EL DefD/RuleD region과
   일치하는지 확인했다. 파일 SHA와 선언·절 위치는 동일한 역사 원문에 연결된다.
5. exporter의 export-index.tsv와 root 집합뿐 아니라 650개 전체 순서도 대조했다.

위치 보존의 역사 소스 근거
- spectec/lib/rewrite/pipeline.ml:37: translated_spec은 Defunctionalize 다음
  Monomorphize를 호출한다.
- spectec/lib/rewrite/translate/defunctionalize.ml:296: specialized_copy는
  원 defid의 it만 변경하고 at는 유지한다. clause record도 at를 유지한다.
- spectec/lib/rewrite/translate/monomorphize.ml:89: mono_id는 원 id의 it만
  변경한다. 317행 이후 복제도 원 정의/절 record의 source region을 유지한다.
- spectec/lib/rewrite/translate/to_ctrs.ml:1955: DecD/RelD가 def_symbols root다.
- spectec/lib/common/source.ml:3: line/column 및 region의 원래 표현.

검증된 개수
- root 650개 = function 498개 + relation 152개.
- 이름 직접 대응 531개 = 정의절이 있는 직접 대응 529개 + empty 선언 2개.
- sanitize로 철자가 달라진 root 30개.
- preparation에서 이름이 달라진 root 89개.
- 원문 절 occurrence 2,438개. specialization끼리 원문 선언과 절을 공유하므로
  이 값은 서로 다른 원문 절의 개수나 독립 결함 개수가 아니다.
- 원EL·원IL·준비된 IL 절의 region 대응 누락 0개.
- 원문79파일 Git blob 검증 성공, 기존 세 실행파일 SHA 불변, pilot manifest 불변.

empty 선언
- ExternFunctionCall_eval_lctk:
  spectec/specs/p4/5-typing/5.04-typing-relation.spectec:6–11, 원문 rule 0개.
- $init_objectState:
  spectec/specs/p4/6-dynamic-runtime/6.4.1-object.spectec:15–16, 원문 clause 0개.

좌표
JSON은 역사 Common.Source 좌표를 그대로 보존한다: line은 1부터, column은
0부터 시작한다. TSV의 표시 column만 1을 더한다. parser가 기록한 끝 위치를
다시 계산하지 않았으므로 식별자 region을 임의의 정확한 토큰 byte 구간으로
재해석하지 않는다. 줄 위치와 원문 파일 SHA가 조사 기준이다.

빌드와 실행
새 목표만 빌드:
  TZ=Asia/Seoul opam exec --switch=spectecx -- dune build \
    --root /root/spectec-core/sweeps/termination-pre-fix-20261208/candidate-8b5bb4d5/spectec \
    replay_audit/source_map.exe -j1
빌드는 monitor 코어 제한 지시가 도착하기 전 0.38초에 완료되었다. 이후 하네스
실행 및 Python 검증은 taskset -c 14,15,30,31에서 수행했다. 실제 실행 argv와
KST 시각은 invocation.json에 있다. 기존 출력 덮어쓰기는 하네스가 거부한다.

이미 생성된 raw 자료의 오프라인 재검증/표 생성:
  TZ=Asia/Seoul taskset -c 14,15,30,31 python3 -B \
    docs/research/2026-12-08-pre-fix-termination/source-map/build_source_map.py

범위 제한
생성된 root의 이름이 달라도 원문의 선언·절이 같을 수 있다. 이 매핑은 해당
source origin의 증거이지, specialization 전후 본문이 텍스트상 동일하다는
주장이 아니다. 실제 650개 정의의 수동 source 진단은 후속 조사로 남는다.
