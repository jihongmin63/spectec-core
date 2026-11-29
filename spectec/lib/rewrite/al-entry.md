# AL 입력 전환 검증 — 2026-11-29 KST

## 대상과 경계

기존 rewrite 기준은 `rewrite_paper`의 `1e73f5bf4b3416b8284f626e7d33aefff74a0045`다.
도입 대상은 spectecx upstream [PR #153](https://github.com/kaist-plrg/spectecx/pull/153)의
merge commit `3662f95f9cb0c1069035623febe6298cce1f74ca`이며, 첫 부모
`864a17eecb70a074a54403c7f3134f17b52d2b08`와의 차이를 적용한다.
이 첫 부모는 작업 브랜치에 이미 병합돼 있던 upstream 지점이다.

이 버전은 기존 elaboration 안의 바인딩·반복 차원 분석을 `pass/algo/`로
분리한다. 따라서 새 분석 알고리즘을 만들거나 p4-spectec의 AL을 이식할 필요가 없다.
`Lang.Al`은 정의·규칙·절·전제·반복의 입출력 정보를 소유하고,
표현식·타입·값은 `Lang.Il`의 자료형을 공유한다. 두 spec 타입은 별개다.

연결한 경로는 다음과 같다.

```text
EL → Spectec.elaborate_and_algorithmize → Lang.Al.spec
   → Rewrite.compile
   → Defunctionalize → Monomorphize → To_ctrs (+ Builtin)
   → Gensym → orient_conds → 기존 분석/실행 백엔드
```

이 upstream 버전의 인터프리터 모드 이름은 여전히 `Il`이지만 입력은 AL이다.
후속 upstream 변경이나 이름 변경을 함께 가져오지 않는다. 로컬 OCaml
p4-spectec 및 `metasq@226be9a8`은 이 AL 버전과 동일시하지 않는다.

## 기준선과 비교 기준

원자료는 저장소의 `_test/al-entry-20261129/`에 보존한다.

- `source-head.tar`, `initial.patch`, `preexisting/`, `preexisting.sha256.json`:
  작업 전 소스·변경 파일의 복사본과 해시.
- `bin/il-main.exe`, `bin/il-snapshot_pipeline.exe`, `bin/il-snapshot_pipeline.ml`:
  변경 전 실행 파일 및 비교 도구 소스.
- `al-source-overlay.tar`, `al-source.sha256.json`, `al-source-deleted.json`,
  `bin/al-*.exe`: 전환 후 구현 파일·삭제 목록·해시와 고정 실행 파일.
- `upstream.patch`, `metadata.json`, `input-tool-sha256.json`, `spec-inputs.json`:
  도입 범위, 버전, 입력 순서 및 도구·입력 해시.
- `il/`, `al/`: 단계별 생성물과 실행 원문. `commands.json`은 명령·종료 코드·시간을
  기록한다. 추가 작은 증인은 `supplemental-commands.json`에 기록한다.
- `capture.py`, `compare.py`, `witness_runs.py`, `check_confluence.py`:
  같은 입력을 직렬 재실행하고 대조하는 도구.

`snapshot_pipeline`은 두 목표의 전체 CTRS를 문자열과 OCaml Marshal 값으로
저장한다. 변수·규칙의 순서, 규칙 중복, 조건의 방향과 순서, `owise`를 유지한다.
선언 루트 목록, 심볼 arity, 모든 루트의 슬라이스 대응, 각 고유 슬라이스의
규칙을 저장한다. 분석 목표는 각 고유 슬라이스의 Maude 서명·모듈과 종료성
TRS·통계를 함께 저장하며, 슬라이스 서명에는 전체 시스템의 `sig_rules`를 준다.
TRS는 실제 종료성 경로인 `Termination.trs_of_slice`를 사용하므로
`proof_surface`의 dead binder 복원도 포함한다.
전체 native 모듈과 구조적 실행 모듈도 비교한다.

**생성물 비교에는 이름·순서·변수의 정규화를 하지 않는다.** 저장된 파일 전체의
바이트를 비교한다. MD5는 고유 슬라이스의 식별·중복 제거와 파일 이름에 쓰고,
최종 대조 manifest는 SHA-256을 사용한다. 실행 비교는 CLI 출력과 종료 코드를 비교한다. CLI의
인터프리터 대조 자체는 기존 `Of_maude.canonicalize`를 사용하지만,
IL 실행과 AL 실행 사이의 Maude 출력은 별도로 그대로 비교한다.
직접 Maude 증인은 원문을 보존하고 시간·rewrite 통계를 제외한 `result` 블록을 비교한다.

**최종 비교: 6,864개 생성 파일 전부 동일, 차이 0개.**
`comparison.json`과 `il-artifacts.sha256.json` / `al-artifacts.sha256.json`에
파일별 근거를 기록했다. 이름·순서·조건·중복 규칙·서명을 정규화하지 않았다.

| 입력 명세 | 분석 규칙 | 실행 규칙 | 루트 수 | 고유 분석/실행 슬라이스 |
|---|---:|---:|---:|---:|
| P4 | 38,691 | 16,682 | 1,020 | 828 / 827 |
| P4-old | 29,598 | 13,145 | 587 | 490 / 490 |
| impty-base | 245 | 135 | 9 | 9 / 9 |
| impty-closure | 288 | 178 | 9 | 9 / 9 |
| 작은 증인 6개 합계 | 66 | 36 | 13 | 13 / 13 |

각 목표의 루트 **1,638개 전부**를 비교했다. 고유 슬라이스는 두 목표 합계
2,697개이며, 고유 분석 슬라이스의 종료성 TRS **1,349개 전부 동일**,
export 오류는 0개다. 새 예산 기반 종료성 증명 스윕은 실행하지 않았다.

실행 패널은 `advance_ebpf.p4`, `valid_ebpf.p4`, `const.p4`, `issue1717.p4`다.
모든 행에서 IL·AL의 stdout·stderr·종료 코드가 그대로 같았다.

| 명세 / 경로 | 실제 결과 | 종료 코드 |
|---|---|---:|
| P4 native | 4/4 `MATCH` | 0 |
| P4 구조적 | 4/4 `MATCH` | 0 |
| P4-old native | 3개는 Maude 결과가 있으나 `interp FAILED`, 1개는 stuck | 1 |
| P4-old 구조적 | 4개 모두 stuck | 1 |

P4-old 행은 **기존 실패 결과의 보존**이며 성공한 오라클 비교로 세지 않는다.
과거 1,227개 전체 corpus 검증을 이번 AL 전환에서 재실행한 것은 아니다.
초기 기준선 실행의 잘못된 include 경로 시도는 `setup-invalid-includes-*`로
격리했고, production 코드 변경 전에 올바른 경로로 패널 전체를 다시 실행했다.
표와 최종 비교는 그 유효한 기준선만 사용한다.

작은 실행 증인 10개(두 표면 각각 5개)의 `result` 블록도 모두 동일했다.
세 합류성 증인의 CRC/ChC는 각각 `YES/YES`(동일 출력),
`MAYBE/YES`(상이 출력), `YES/YES`(출력 없는 중복 성공)로 유지됐다.
실행 원문과 설정은 각 `il/`, `al/`의 로그 및 JSON에 보존했다.

## 회귀 검사와 golden 갱신

[직접 AL 회귀 검사](../../test/rewrite/test_al_entry.ml)는 알고리즘화된 AL의
본문과 조건을 바꾸고 AL 전용 `LetPr`를 삽입한다. 두 번역 목표에서 본문의
변화가 실제 CTRS에 반영되고, 실행 목표에서 바뀐 guard와 바인더가 조건에 남는 것을 확인한다.
도입 전에는 `Unbound module Lang.Al`로 실패했고, 도입 후 통과했다.

빌드와 다음 검사가 통과했다 (`targeted-tests-final.log`).

```sh
TZ=Asia/Seoul opam exec --switch=spectecx -- dune runtest -j 2 \
  spectec/test/rewrite spectec/test/algo spectec/test/elab spectec/test/cli \
  spectec/test/struct spectec/test/annotate spectec/test/roundtrip/il \
  spectec/test/interp/context spectec/test/interp/relation \
  spectec/test/interp/neg spectec/test/interp/p4
```

현재 브랜치의 P4 명세는 이미 upstream 첫 부모와 15개 파일에서 달랐다.
전환 중 명세 원문은 수정하지 않았다. 보존한 IL 실행 파일과 새 실행 파일로
P4·P4-old 각각의 `elab`→`algo`, `struct`, `annotate` 출력을 대조해 **6/6 바이트
동일**을 확인했다 (`stage-comparison.json`). AL golden의 상대 소스 경로까지
맞춘 별도 비교도 동일했다. 이 근거로 `elab/p4.expected`, `algo/p4.expected`,
`annotate/p4.expected`, `roundtrip/il/p4.expected` 네 곳만 갱신했다.
갱신 전 파일은 `golden-before/`에 보존했다. provenance roundtrip은 모든 전제를
복원했으며, 절 수는 낡은 기대값 2,114개에서 실제 명세의 2,118개로 맞췄다.

독립 코드 검토는 upstream의 166개 변경 경로, AL 전달 경계, 바인딩·조건·중복 규칙,
snapshot 도구와 golden 근거를 확인했다. 중요한 결함은 발견하지 못했고,
MD5 용도에 관한 문서 설명 한 곳을 바로잡았다. 전체 생성물 비교 결과는
이 코드 검토와 별도로 기록한다.

## 지원 범위와 의미 차이

AL #153의 `RelPr`, `RelAssertPr`, `IfPr`, `ElsePr`, `LetPr`, `IterPr`,
`DebugPr`를 기존 규칙·조건 번역으로 처리한다. 이는 AL의 전체 실행 의미를
보존한다는 주장이 아니다. [CORE_LOGIC.md §1.1](CORE_LOGIC.md)의 분석 의미와
연결 정리에 대한 유보를 유지한다.

| 항목 | 전환 전 확인한 처리와 증거 |
|---|---|
| `otherwise` | 실행은 Maude `owise`, 분석은 명시적 배제 조건을 사용한다. `witness-features`의 `fallback(false)`를 실행했다. |
| 부정 | 실행의 관계 실패 totalization과 분석의 `holds_` 반사를 유지한다. 일반 AL 실패·오류 의미와의 일치는 별도 문제다. `negative(false)` 증인이 있다. |
| 바인딩·출력 | AL `LetPr`와 반복 입출력 정보를 조건 매칭에 연결한다. 직접 AL 출력·조건·바인더를 바꾸는 회귀 검사와 기존 중첩 반복 검사를 사용한다. |
| `debug` | 기존 번역은 피연산자 평가를 생략한다. `debug-loop`의 `probe` 슬라이스에는 재귀 호출이 남지 않는다. 이 전환에서 해결된 것으로 보지 않는다. |
| builtin | 기존 구현 표에 있는 builtin과 필요한 명세 생성자에 한정된다. `collections`는 P4형 set 생성자, `features`는 미지원 builtin 및 다른 set 표현의 남은 호출을 보인다. |
| fresh | 기존 상태 전달을 유지한다. native `fresh_pair`는 `FRESH'`, `FRESH''`를 생성한다. 최소 명세의 구조적 표면에는 `cat` 규칙이 없어 호출이 남는 기존 제한도 기록했다. |

예를 들어 debug 증인은 다음과 같다 (`inputs/debug-loop.spectec`).

```text
dec $loop(nat) : nat
def $loop(n) = $loop(n)
dec $probe(nat) : nat
def $probe(n) = n
  -- debug $loop(n)
```

AL 명세의 debug 피연산자 평가라면 `loop` 호출을 평가해야 하지만,
현재 `probe`의 생성 슬라이스는 항등 규칙만 갖는다. 따라서 그 슬라이스의
종료성만으로 이 AL 평가의 종료성을 주장할 수 없다.

또한 `builtin dec $mystery(bool) : bool`를 호출하는 `opaque(false)`는
native에서 `$mystery(bool(false))`로 남는다. `$union_set`은 P4형 생성자
``syntax set<K> = `{ K* `}``일 때 구현 규칙을 만들지만,
`syntax set<K> = K*`인 최소 명세에서는 호출만 남는다. 이 두 형태를 각각
`collections.spectec`와 `features.spectec`에 보존했다.

`fresh_pair()`의 native 결과는
`tuple(tuple(txt("FRESH'"), txt("FRESH''")), txt("FRESH''"))`다.
구조적 최소 명세에서는 공통 규칙 집합을 가지친 뒤 `Gensym`이 `cat` 호출을 넣어
필요한 `cat` 규칙이 빠진다. P4 전체 명세의 실행 성공과 이 최소 명세의 제한을
구별한다. 이러한 의미 보완은 이번 입력 전환에 섞지 않았다.

동일 출력의 중복 후보도 오류로 보는 metasq 의미와 CTRS 합류성은 다르다.
`same-output`, `different-output`, `same-predicate` 증인을 포함하되,
AL 메타 인터프리터를 실행했다고 표현하지 않는다.

기존 `sweeps/termination-full-30m-20261125-153402`는 자체 고정 바이너리와 명세를
사용하는 **IL 실험**으로 보존한다. 본 검증은 새 디렉터리에 기록하며,
기존 판정의 이름을 AL 결과로 바꾸거나 예산 기반 종료성 실험을 병행하지 않는다.
위의 동일성 비교 기준은 `1e73f5bf`의 변경 전 IL 경로다. 진행 중인 실험의
고정 소스(`manifest.json`의 `2b913d6c`)와 그 실험 전체를 새로 대조한 것은 아니다.

## 재현과 보존

`source-head.tar`에 `al-source-overlay.tar`의 구현 파일을 덮고
`al-source-deleted.json`의 경로를 제거하면 빌드에 필요한 전환 후 변경을 복원할 수 있다.
기준선은 원래 HEAD와 보존한 snapshot 도구 소스로 재구성한다. P4 CLI 재현 시에는
해당 버전의 `@install`도 빌드해 실행 파일과 동적 플러그인 버전을 맞춘다.
입력 순서는 `spec-inputs.json`, 프로그램 패널은 `execution-inputs.json`,
명령 인자는 각 `commands.json`에 있다. 이미 채워진 `il/`, `al/`은 덮어쓰지 않는다.

입력·기준선 도구 1,438개 파일의 SHA-256을 재확인해 차이가 없었다.
기존 변경 파일 48개 중 삭제된 파일은 없다. 이 작업은 `CORE_LOGIC.md`와
`todo.md`의 합의 기록을 이어 썼다. 작업 중 `paper/figures/pipeline-overview.tex`,
`paper/sections/background.tex`, `paper/sections/pipeline.tex`의 별도 변경을
관찰했으며, 이 작업에서는 해당 파일을 편집하거나 되돌리지 않았다.
브랜치와 HEAD를 유지하고 커밋·새 worktree를 만들지 않았다.
