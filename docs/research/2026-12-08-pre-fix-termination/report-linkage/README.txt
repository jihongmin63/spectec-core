공개 보고·실제 패치·종료성 증인 연결 검증

검증 결과
- verification.json: 오프라인 assertion 36개 통과. 재현 명령:
  TZ=Asia/Seoul python3 -B docs/research/2026-12-08-pre-fix-termination/report-linkage/verify_linkage.py
- fetch-provenance.json: 공개 GitHub GET 응답 13개의 URL, 수집 KST, HTTP 상태,
  응답 헤더, SHA-256을 보관한다. 공개 PR metadata/files/commits 9개와
  고정 커밋의 수정 전후 원본 소스 4개이다. 원격 댓글·수정·push는 하지 않았다.
- PR 상태는 이번 수집 시점의 상태이며, 기존 상위 디렉터리 pr-*.json의 핵심
  상태·head·병합 정보와 일치한다. 최초 발견 커밋은 미확정이다.

1. 폭 0 디코더: PR 287과 로컬 442054ee
   https://github.com/kaist-plrg/p4-spectec/pull/287
   공개 head: dc6b65833b78059043e2c9b78a53a4aa15497077
   상태: closed, merged=true
   병합: efbb2fb2e62e32cee774ef0c307d84123dc16f37
   공개 보고: 2026-08-21 10:23:45 KST
   병합 시각: 2026-08-22 21:08:06 KST

   PR의 p4spec/lib/interface/builtin/numerics.ml와 로컬
   spectec/targets/p4/builtins/numerics.ml에서 bitstr_to_int' 함수의 수정 전후
   실행 코드가 각각 일치한다. 비교는 OCaml 주석과 공백만 제거했다.
   w <= 0이면 0을 반환하고, 나머지 재귀 보정은 그대로 두는 수정이다.
   실제 순환은 decode(0,0) -> decode(0,-1) -> decode(0,0)이다.

   로컬 8b5bb4d5 -> 442054ee diff는 native numerics.ml뿐 아니라
   rewrite/translate/builtin.ml에도 같은 수정의 분석 규칙을 넣는다:
   재귀 절 공통 조건 0 < w, 별도 w <= 0 -> 0 규칙.
   분석 규칙 변경은 PR 287의 파일 목록에는 없는 로컬 대응 수정이다.
   따라서 전체 로컬 커밋과 공개 PR 전체가 동일한 패치라고 주장하지 않는다.

   PR 287은 unsigned $un_minus의 modulo wrapping 기능 수정도 포함한다.
   이 hunk는 별개의 값 범위 정확성 문제이며 종료성 결함 집계에서 제외한다.
   해당 기능 버그는 로컬 8b5에도 남아 있지만 이번 두 로컬 수정의 대상이 아니다.

2. 빈 패턴 strip: PR 292/293과 로컬 87ec9d37
   https://github.com/kaist-plrg/p4-spectec/pull/292
   https://github.com/kaist-plrg/p4-spectec/pull/293
   공통 head/단일 commit: f0a19eb40b9261570d4bfe02464989247fe9350c
   공통 실제 commit parent: da36ac3c434cd291940293a63da64544307730a3
   PR 292: closed, merged=false, merged_at=null
   PR 293: open, merged=false, merged_at=null
   PR 292의 merge_commit_sha 필드가 존재해도 merged=false이므로 병합으로
   해석하지 않는다. PR 293의 최신 base SHA와 실제 commit parent도 구분한다.

   두 PR은 6개 파일의 경로·postimage SHA·patch가 모두 일치한다.
   별도 결함 두 건으로 집계하면 안 된다. PR 293 본문은 prefix를 설명하지만
   실제 동일 패치는 prefix와 suffix 두 helper 모두 수정한다.

   spec/0-aux/0.0-stdlib.watsup의 수정 전후 전체 파일은 로컬
   spectec/specs/p4/0-aux/0.0-stdlib.spectec의 수정 전후와 바이트 단위로 같다:
   before blob 091b26015ed63805afd3d74c9765d0ac918bd9c3
   after  blob e70894521bd3cd65ea5d8f628daa7de2f219319f
   재귀 절에 |pattern| > 0을 추가하고, fallback을 otherwise로 바꾼다.
   실제 순환은 strip_*_rec("x", "") -> strip_*_rec("x", "")이다.
   빈 패턴은 starts_with/ends_with가 true이고 strip builtin이 항등이므로
   재귀 호출 인자가 그대로 반복된다.

3. 증인 및 집계 범위
   기존 witnesses/full-input-cycle-embeddings.json에 확인된 ground TRS 순환:
   bitstr_to_int를 포함하는 전체 exported slice 152개,
   strip_prefix_rec 1개, strip_suffix_rec 1개, 합계 154개.
   이는 두 결함 계열·세 helper의 증인이 여러 TRS에 포함된 수이다.
   154개의 독립 결함 또는 모든 source root에서의 도달성을 뜻하지 않는다.

   기존 before replay: decoder 91스텝, prefix 33스텝, suffix 76스텝 순환.
   기존 fixed decoder replay: 7스텝으로 0에 도달.
   fixed strip의 TRS target replay는 not_found이다. 역사 분석 fallback의
   ruleless nested isStuckHead 한계가 기록되어 있어, 이를 TRS 반환 성공이나
   일반 source/TRS 대응 증명으로 바꾸어 표현하면 안 된다.
   기존 전체 79개 파일 기반 bounded interpreter 관측에서는 수정 전 세 경계
   입력의 상태 반복과 수정 후 0/"x" 반환이 확인되어 있다.
   이번 연결 검증은 해당 산출물만 읽었으며 interpreter/solver를 재실행하지 않았다.

   PR 292는 그 upstream revision에서 suffix의 비빈 패턴 호출 3곳을 언급한다.
   로컬 8b5에서는 두 _rec helper의 자기 재귀 외 호출부가 없다.
   같은 stdlib 파일이라고 다른 전체 명세의 호출부 주장을 옮기지 않는다.

4. 연대기 제한
   로컬 후보 8b5bb4d5: 2026-09-04 13:28:11 KST
   PR 292 공개:       2026-09-04 14:56:29 KST
   PR 293 공개:       2026-09-05 19:11:37 KST
   로컬 decoder 수정: 2026-09-07 11:41:11 KST
   로컬 strip 수정:   2026-09-07 11:41:25 KST

   실제 선형 로컬 이력은
   8b5bb4d5b965340b2e7b9b9ee3c749b2292ac586
     -> 442054eeb388b11554173f4f23a9f43db15aa92f
     -> 87ec9d376ae74dd23e4cc79ac8f407e92c16a768 이다.
   8b5는 두 로컬 수정 전의 실제 전체 스냅샷이지만, PR 287의 공개 및 병합보다
   늦다. 최초 공개 보고 전 스냅샷이나 최초 발견 커밋이라고 부르면 안 된다.
   수정 커밋·PR 작성 시각만으로 exact first-discovery commit을 확정할 수 없다.
