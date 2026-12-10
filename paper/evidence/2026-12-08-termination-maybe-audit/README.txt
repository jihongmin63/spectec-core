2026-12-08 종료성 MAYBE 전수 조사 (시각: KST)

범위
  사용자 확정 기준: 여섯 도구 중 YES가 없고 하나 이상 MAYBE인 289개 정의.
  함수 95개, 관계 194개. 원문 절 1,324개 인스턴스, 서로 다른 원문 정의 288개.
  repeat_의 타입 특수화 두 개가 동일한 원문 정의를 공유한다.
  MAYBE는 도구가 반환한 결과이며 TIMEOUT/RESOURCE_LIMIT/ERROR와 구분한다.
  여섯 도구가 전부 MAYBE인 정의는 0개이다. 이는 최종 조사 기준이 아니다.

데이터 출처
  paper/data/2026-12-06-134552/termination.tsv 및 metadata.json.
  sweeps/termination-full-30m-20261125-153402/spec 의 측정 시점 원문.
  audit.py는 1,020개 정의 x 6개 도구의 최종 작업 기록 6,120개를 대조한다.
  verify_census.py는 측정 원문 103개 파일 해시, 선정 집합, 각 원문 절의
  위치/개수, 확정 증인의 도구 판정, 현재 소스 동일 여부를 검사한다.

읽을 파일
  census.tsv / census.json: 289개 전체의 정의별 검토. 원문 위치, 판정,
    재귀/의존관계 진단, 증인 및 패치 상태. 표본 조사가 아니다.
  findings.json: 재현으로 확인된 결함 6가지와 영향받는 정의 6개,
    구체적 근거 및 측정본/현재본 해시 대조 결과.
  functions.json, static-relations.json, runtime-relations.json:
    최초 원문 검토 기록. potential_defect는 후보 분류이며, 최종 확인 여부는
    findings.json과 이를 반영한 census.json의 confirmed_findings를 따른다.
  numeric-reachability.json: 수치 증인이 원문 타입 검사/캐스트/평가 규칙을
    통해 해당 helper로 전달되는 경로. 전체 P4 프로그램 실행은 아니다.
  probes/numeric-replay.json: 산술 재현 11개(오류 증인 7개, 대조군 4개).
  runtime-probes/results.json, provenance.json: 실행 규칙 재현 4개와
    원문 규칙 바이트 보존 해시. *.spectec 및 *.log가 입력과 출력이다.
  probes의 이전 *-results.json은 탐색 기록이며 numeric-replay.json이
    최종 재실행 기록이다.

확인된 결함 (모두 이번 선정 집합을 검토하다 발견)
  1. bin_div/bin_mod: unsigned 비트 값을 signed로 해석.
     8w254 / 8w2: 기대 127, 관측 255.
     8w254 % 8w128: 기대 126, 관측 254.
  2. bin_div: 나머지가 있는 나눗셈에 exact-division 원시 연산을 사용.
     127 / 2: 기대 63, 관측 Assert_failure.
     음수 자체가 assertion 원인이 아니다. 나머지 0 요구가 원인이다.
  3. bin_shl/bin_shr: 정수 시프트 양을 왼쪽 피연산자 폭으로 디코딩.
     8w1 << 256: 기대 0, 관측 1.
     8w255 >> 256: 기대 0, 관측 255.
  4. Call_eval: header union isValid의 조건 반전.
     모두 invalid이면 true, valid member가 있으면 false.
  5. Call_eval: pop_front가 nextIndex 대신 전체 크기로 새 인덱스를 계산.
     크기 3, nextIndex 0, pop_front(1): 기대 0, 관측 2.
  6. Lvalue_eval: slice index 평가가 반환한 EC_2/ARCH_2를 버리고
     EC_1/ARCH_1을 반환. counter를 1로 갱신한 의존관계 결과가 0으로 사라짐.

  수치 정의 네 개의 MAYBE 도구: NaTT, NaTT++, NTI.
  Call_eval/Lvalue_eval의 MAYBE 도구: NaTT++, NTI.
  전체 여섯 도구의 다른 판정은 findings.json과 census.tsv에 그대로 있다.
  모든 결함은 측정본과 현재 로컬 소스에 남아 있다. 이 조사에서 명세 패치를
  적용하거나 커밋/외부 보고를 하지 않았다. upstream 패치 상태는 확인하지 않았다.

판정의 한계
  전수 검토는 선택된 289개 root의 모든 원문 절을 읽었다는 뜻이다.
  호출되는 모든 함수의 모든 입력에 대한 종료성/정확성 증명을 뜻하지 않는다.
  census의 source_descent_argument와 finite_composition은 원문 검토 분류이며
  도구의 YES 판정을 추가하지 않는다. 아직 미결인 입력 불변식도 기록했다.
  capture_avoiding의 환경 키 누락과 비정규 범위 값 등은 입력 계약/도달성을
  확정하지 못해 실제 버그로 세지 않았다. 언어가 허용하는 무한 루프와 파서
  순환은 의도된 발산으로 분리했다.
  재현은 설치된 d5dd138 IL 인터프리터에 원문 절을 추출하여 실행했다.
  측정 실행 파일과 다르며 전체 P4 frontend/프로그램 실행이 아니다.
  runtime harness의 축약 타입과 의존관계 대역은 파일 주석과 provenance에
  명시했다. 특히 상태 전달 증인은 Exprs_eval 대역이 만든 갱신을 원문 규칙이
  버림을 확인한다. 실제 P4 함수 호출 전체를 실행한 것이 아니다.
  이 오류들은 값/실패/상태 전달 오류이며, MAYBE의 원인 또는 비종료 증인이
  입증된 것은 아니다. 과거 수정 완료 증인은 현재 발견 건수에서 제외했다.

재실행 (저장소 루트, 도구 재측정 없음)
  TZ=Asia/Seoul python3 docs/research/2026-12-08-termination-maybe-audit/audit.py
  TZ=Asia/Seoul python3 docs/research/2026-12-08-termination-maybe-audit/verify_census.py
  TZ=Asia/Seoul python3 docs/research/2026-12-08-termination-maybe-audit/run_numeric_probes.py
  TZ=Asia/Seoul python3 docs/research/2026-12-08-termination-maybe-audit/run_runtime_probes.py
  probe 스크립트는 임시 디렉터리에서 OCaml 하네스를 빌드하고 사례를 직렬 실행한다.
  /root/.opam/spectecx의 설치 패키지가 필요하며 interpreter-identity.json에
  해당 패키지와 컴파일러 해시가 기록되어 있다.

기대 동작 참고
  P4-16 v1.2.5, 8.6(시프트), 8.8(정수 나눗셈), 8.18(스택), 8.19(유니온).
  https://p4.org/wp-content/uploads/sites/53/2024/10/P4-16-spec-v1.2.5.html
  unsigned div/mod 증인은 frozen 타입 규칙이 허용한 BIT 입력의 산술 기준과
  비교했다. 해당 표준 판본의 fixed-width 연산 목록에서 div/mod 지원을
  별도로 확인했다는 주장은 하지 않는다.

논문 반영 (사용자의 후속 범위 지정에 따라 정정)
  논문에는 종료성/합류성의 위반 근거가 있는 명세 결함만 남긴다.
  위 여섯 기능 오류에는 현재 그러한 근거가 없으므로 4.4절의 표와 사례 설명을
  제거했다. 재현 자료는 독립 기능 오류 기록으로 보존한다.
  property-scope.json: 과거 오류의 현재 판정/수정 상태와 이번 제외 판단.
  이번 조사로 확정한 새 종료성/합류성 명세 결함은 0개이며, 기존 오류의 재발견도
  확인하지 못했다. 이는 모든 대상에 버그가 없거나 종료/합류한다는 주장이 아니다.
  prefix/suffix는 현재도 MAYBE이지만 측정 원문에 양수 길이 가드가 이미 있다.
  실행 관계의 의도된 순환과 입력 불변식 미결도 실제 명세 결함과 구분한다.
  paper/sections/case-study.tex 4.4: 전수 범위, 성질별 증인 기준, 기존 수정 반영,
  직접 의미 입력에서의 순환과 명세 결함의 구분.
  paper/sections/discussion.tex: 종료성 증명 난점과 비용/환경 분석.

버전과 우리 보고의 기여 반영 (후속 지시)
  version-provenance.json에서 측정 명세를 2026-11-14 로컬 2b913d6c로 고정했다.
  현재 작업 트리의 명세 103개 파일도 이 버전과 모두 같다. 현재 저장소 HEAD나
  현재 번역기 버전과 측정 실행 파일이 같다는 뜻은 아니다.
  원문은 upstream P4-SpecTec 89a37425ebfe를 이식하고 로컬 가드/타깃 적응을
  포함한 SpecTecX 버전이다. 순수 upstream release로 표현하지 않는다.
  우리의 과거 종료성 발견 2유형/3개 정의는 논문 기여로 다시 포함했다.
  prefix/suffix: 수정 전 같은 입력 재귀. 로컬 수정은 측정본에 포함된다.
    PR #292는 미병합 종료, 후속 #293은 2026-12-08 조회 기준 open이다.
  bitstr_to_int: 폭 0에서 0 -> -1 -> 0 순환. PR #287은 upstream main에 병합됐다.
    원명세 helper 두 개와 native builtin 하나임을 구분한다.
  pre-fix source replay revision과 측정 브랜치 fix revision의 전체 커밋은 다르나
  해당 파일 patch-id가 같고 측정 revision의 조상임을 확인했다.
  합류성 관련 varbit 절 중첩은 우리 Issue #168/PR #169로 보고·병합된 수정이다.
    순서 있는 실행 의미의 버그로는 확정하지 않아 Discussion에 의미 차이로 남긴다.
  현재 289개 전수 조사에서 새 종료성/합류성 결함이 확인되지 않았다는 결론과
  과거 우리의 발견·수정 기여를 구분한다. 두 버전의 수치를 검출률로 합치지 않는다.
  일반 기능 오류는 논문에 보고하지 않으며, 기존 내부 재현 기록만 보존한다.
