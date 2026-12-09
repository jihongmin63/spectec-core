# meta2 extern 문법 및 confluence 검증 구현 계획

> **Codex 실행 지침:** 이 계획은 `superpowers:executing-plans` 절차로 실행한다. 각 작업은 테스트 실패를 먼저 확인하고, 최소 구현으로 통과시킨 뒤 다음 작업으로 넘어간다. 사용자가 커밋 시점을 정하므로 모든 변경은 `feat/extern-meta-confluence` worktree에 미커밋 상태로 둔다.

**목표:** `p4-spectec/meta2`의 `extern syntax`, `extern relation`, `rulegroup`을 현재 프런트엔드와 rewrite 분석 경로에서 지원하고, AL/SL 명세의 심볼별 MFE Church-Rosser 결과를 재현 가능한 TSV와 로그로 남긴다.

**구조:** EL은 세 구문을 원문 구조대로 보존한다. elaboration context는 외부 타입과 외부 관계를 일반 정의와 구분하고, IL은 외부 선언을 명시적으로 보존하되 rulegroup은 기존 관계의 평평한 rule 목록으로 내린다. rewrite는 외부 타입을 보수적으로 `Val`에 배치하고 외부 관계를 규칙 없는 typed operator로 선언한다.

**기술:** OCaml, Menhir, Dune cram tests, SpecTec EL/IL elaborator, `spectec.rewrite`, Maude 3.5.1, MFE CRC/ChC.

---

## 작업 1: 사용자 관점 회귀 테스트를 먼저 추가

**파일:**
- 새 파일: `spectec/test/cli/extern-meta.t`

1. cram test 안에서 다음 세 fixture를 생성한다.
   - `valid.spectec`: `extern syntax json`, input hint가 있는 `extern relation External`, ordinary `relation Eval`, 두 rule이 든 `rulegroup Eval/main`을 함께 사용한다.
   - `mismatched-group.spectec`: `rulegroup Eval/main` 안에 `rule Other/bad`를 둔다.
   - `rule-for-extern.spectec`: `extern relation External` 뒤에 `rule External/bad`를 둔다.
2. positive case는 아래 동작을 요구한다.
   - `spectec elab valid.spectec`가 성공한다.
   - `spectec rewrite --ctrs --list-symbols valid.spectec`에 `Eval`은 있고 `External`은 없다.
   - `spectec rewrite --ctrs --symbol Eval valid.spectec`의 module signature에 외부 관계 operator가 있고, 그 operator를 lhs head로 가진 equation은 없다.
3. negative case 두 개는 exit code 1과 위치가 포함된 elaboration 오류를 요구한다.
4. 실행: `TZ=Asia/Seoul opam exec --switch=spectecx -- dune runtest test/cli --force`
5. 기대: 현재 파서가 `extern`에서 실패해 test가 RED임을 확인한다. `.t` 파일의 기대 출력은 구현 목표에 맞춰 두고, 실패 출력을 정답으로 승격하지 않는다.

## 작업 2: EL과 파서에 외부 선언 및 rulegroup 추가

**파일:**
- 수정: `spectec/lib/pass/parse/lexer.mll`
- 수정: `spectec/lib/pass/parse/parser.mly`
- 수정: `spectec/lib/lang/el/types.ml`
- 수정: `spectec/lib/lang/el/free.ml`
- 수정: `spectec/lib/lang/el/eq.ml`
- 수정: `spectec/lib/lang/el/print.ml`
- 수정: `spectec/lib/lang/el/unparse.ml`

1. lexer/parser에 `EXTERN`, `RULEGROUP` token과 `extern syntax`, `extern relation`, `rulegroup R/group { ... }` production을 추가한다.
2. EL에 다음 노드를 추가한다.
   - `ExternSynD of id * hint list`
   - `ExternRelD of id * nottyp * hint list`
   - `rule = (relid * ruleid * exp * prem list) phrase`
   - `RuleGroupD of relid * groupid * rule list`
3. 기존 단일 `rule R/name:`도 1개짜리 `RuleGroupD`로 파싱해 하나의 elaboration 경로만 유지한다.
4. EL free-variable 계산, structural equality, diagnostic printer, canonical unparser에 새 노드를 추가한다. unparser가 출력한 valid fixture를 다시 parse할 수 있게 braces와 내부 `rule`을 출력한다.
5. 실행: `TZ=Asia/Seoul opam exec --switch=spectecx -- dune build lib/lang/el lib/pass/parse`
6. 기대: parser/EL은 컴파일되고 positive cram은 elaborator의 미처리 노드까지 진행해 여전히 RED다.

## 작업 3: elaboration context와 IL에 외부 선언 모델 추가

**파일:**
- 수정: `spectec/lib/lang/il/types.ml`
- 수정: `spectec/lib/lang/il/free.ml`
- 수정: `spectec/lib/lang/il/print.ml`
- 수정: `spectec/lib/lang/il/print_debug.ml`
- 수정: `spectec/lib/pass/elaborate/ctx/ctx.ml`
- 수정: `spectec/lib/pass/elaborate/elaborate.ml`
- 수정: 컴파일러가 지목하는 EL/IL def 소비자 중 새 노드를 단순 보존하거나 무시해야 하는 파일

1. IL `def'`에 `ExternTypD { synid }`와 `ExternRelD { relid; reltyp }`를 추가한다.
2. `Ctx.Typdef.t`에 `Extern`을 추가한다. 외부 타입은 type parameter가 없으며 `VarT` 조회에는 성공하지만, constructor/field lookup에는 참여하지 않는다.
3. `Ctx.Rel.t`를 `Extern of Il.reltyp | Defined of Il.reltyp * Il.rule list`로 바꾼다. 공통 signature accessor와 defined-rule accessor를 분리하고 dataflow context의 관계 타입 조회도 공통 accessor를 사용한다.
4. `elab_def`에 다음 경로를 추가한다.
   - `ExternSynD`: 중복을 검사해 `Ctx.Typdef.Extern` 등록, IL `ExternTypD` 방출.
   - `ExternRelD`: 기존 relation notation/input hint elaboration을 재사용해 external context 등록, IL `ExternRelD` 방출.
   - `RuleGroupD`: inner rule의 relid가 group relid와 같은지 먼저 검사하고 source order로 기존 rule elaboration을 호출.
5. group 안의 `ElsePr` 수를 검사한다. ordinary rule과 `otherwise` rule의 혼합 또는 복수 `otherwise`를 오류로 거부한다.
6. `Ctx.Rel.add_rule`은 외부 관계를 명시적으로 거부하고 source-region elaboration error를 낸다. 이 오류는 `rule-for-extern.spectec`이 고정한다.
7. 관계 rule을 IL `RelD.rules`로 채우는 후처리는 `Defined`에만 적용하고 `ExternRelD`는 그대로 둔다.
8. IL free-variable와 두 printer에 외부 선언을 추가한다. 외부 선언에는 body/rule이 없으므로 free-variable 집합은 비어 있다.
9. 실행: `TZ=Asia/Seoul opam exec --switch=spectecx -- dune build bin/main.exe`
10. 기대: valid fixture가 elaboration까지 성공하고 두 negative fixture가 의도한 elaboration 오류에서 실패한다.

## 작업 4: rewrite 분석 표면에 외부 타입과 관계 연결

**파일:**
- 수정: `spectec/lib/rewrite/translate/spec_index.ml`
- 수정: `spectec/lib/rewrite/translate/to_ctrs.ml`
- 수정: `spectec/lib/rewrite/translate/defunctionalize.ml`
- 수정: `spectec/lib/rewrite/translate/monomorphize.ml`
- 수정: `spectec/lib/rewrite/translate/var_hints.ml`
- 수정: `spectec/lib/rewrite/maude/maude_sorts.ml`
- 수정: `spectec/lib/rewrite/maude/to_maude.ml`
- 수정: `spectec/lib/rewrite/maude/of_maude.ml`
- 수정: 새 IL def에 대해 exhaustiveness가 깨지는 기타 rewrite 파일
- 수정: `spectec/test/cli/extern-meta.t`

1. 모든 spec transform은 외부 선언을 순서와 identity 그대로 보존한다.
2. `Spec_index`는 `ExternRelD`의 `reltyp`을 relation signature table에 넣고, `ExternTypD`에는 constructor/type-definition entry를 만들지 않는다.
3. `To_ctrs.rules_of_def`와 `def_symbols`는 두 외부 선언에서 빈 결과를 낸다. 외부 관계 호출 term은 기존 `rel_sym` spelling을 그대로 사용한다.
4. `Maude_sorts`는 external relation의 input/output mode를 이용해 operator domain/codomain을 복구한다. 외부 타입에는 dedicated sort를 만들지 않고 기존 opaque-type fallback인 `Val`을 사용한다.
5. `To_maude`/`Of_maude`의 관계 signature lookup이 external relation을 인식하게 한다. 외부 관계를 builtin/effectful/defined rule 집합에는 넣지 않는다.
6. cram assertion을 구체화한다: external operator declaration은 정확히 1개, external-headed equation은 0개, `--list-symbols`에는 ordinary relation만 1개다.
7. 실행: `TZ=Asia/Seoul opam exec --switch=spectecx -- dune runtest test/cli --force`
8. 기대: `extern-meta.t` 전체가 GREEN이다.

## 작업 5: 기존 동작 회귀 검증

**파일:**
- 테스트: `spectec/test/rewrite/`
- 테스트: `spectec/test/cli/`
- 필요할 때만 수정: 새 variant를 exhaustive하게 처리하지 못한 비-rewrite consumer

1. 빌드: `TZ=Asia/Seoul opam exec --switch=spectecx -- dune build bin/main.exe`
2. 핵심 rewrite test: `TZ=Asia/Seoul opam exec --switch=spectecx -- dune build @test/rewrite/runtest`
3. CLI test: `TZ=Asia/Seoul opam exec --switch=spectecx -- dune runtest test/cli --force`
4. 전체 test: `TZ=Asia/Seoul opam exec --switch=spectecx -- dune runtest`
5. 새 실패가 실제 결함이면 원인을 추적해 최소 수정 후 해당 좁은 test부터 다시 실행한다. 기존 unrelated failure라면 명령, 출력, 재현 여부를 기록하고 제품 코드는 건드리지 않는다.

## 작업 6: upstream meta2 AL/SL 번역 검증

**파일:**
- 입력: `/root/spectec-core/_test/p4-spectec-meta2-upstream/spec-meta/common/*.watsup`
- 입력: `/root/spectec-core/_test/p4-spectec-meta2-upstream/spec-meta/al/*.watsup`
- 입력: `/root/spectec-core/_test/p4-spectec-meta2-upstream/spec-meta/sl/*.watsup`
- 새 산출물: `/root/spectec-core/_test/meta2-confluence-20260914/translation/`

1. KST 환경과 정확한 upstream commit을 manifest에 기록한다.
2. common 파일 뒤에 AL 또는 SL 파일을 lexical order로 붙여 각각 `spectec rewrite --ctrs --list-symbols --sizes`를 실행한다.
3. 각 spec set 전체에 대해 `spectec rewrite --ctrs`를 실행해 Full Maude module 생성이 완료되는지 확인하고 stdout/stderr를 별도 파일로 저장한다.
4. 실패하면 첫 오류 하나만 원인 규명하고 한 변수만 바꿔 재실행한다. parser/elaborator 호환 범위를 임의로 넓히지 않고 meta2가 실제 사용하는 구조에 한해 구현한다.
5. 성공 시 AL/SL별 심볼 수, 최대 slice rule 수, generated module byte 수를 `translation/summary.tsv`에 남긴다.

## 작업 7: 심볼별 confluence를 직렬 측정

**파일:**
- 새 산출물: `/root/spectec-core/_test/meta2-confluence-20260914/confluence/`

1. AL과 SL을 따로 측정한다. 무거운 MFE 호출은 항상 한 process씩 직렬 실행한다.
2. 각 spec set에서 이전 결과 TSV가 없는 것을 확인한 뒤 plain 60초 전체 sweep을 실행한다.
   - `TZ=Asia/Seoul ... spectec confluence --all --timeout 60 --out al-plain-60.tsv ...`
   - `TZ=Asia/Seoul ... spectec confluence --all --timeout 60 --out sl-plain-60.tsv ...`
3. plain 60초의 non-YES symbol 목록으로 새 TSV를 만들고 plain 300초를 실행한다. 기존 60초 TSV의 행을 덮어쓰거나 같은 컬럼에 합치지 않는다.
4. 300초에도 non-YES인 symbol만 대상으로 또 다른 새 TSV에서 `--crc-normalize --timeout 300`을 실행한다.
5. 각 단계의 시작/종료 시각, exact command, exit status, stdout/stderr를 KST 로그에 기록한다. checker process timeout은 `TIMEOUT`으로 유지한다.
6. `YES`/`MAYBE`/`TIMEOUT`/`ERROR` 수를 AL/SL 및 단계별로 집계한다. `MAYBE`와 `TIMEOUT`은 미증명으로 보고하고 결함으로 분류하지 않는다.

## 작업 8: 완료 전 증거와 변경 검토

**파일:**
- 수정: `/root/spectec-core/_test/meta2-confluence-20260914/README.md`
- 검토: worktree의 모든 tracked 변경

1. `git diff --check`와 `git status --short`를 실행한다.
2. `git diff --stat` 및 관련 diff를 검토해 이번 작업 밖 파일이 바뀌지 않았는지 확인한다.
3. 작업 5의 test 명령을 현재 HEAD에서 한 번만 최종 실행하고 실제 exit code를 기록한다.
4. README에 다음을 기록한다: tool commit/branch/worktree, upstream commit, 모델링 가정, 실행 명령, translation 결과, confluence 단계별 결과, non-YES symbol, 로그/TSV 경로.
5. 사용자에게 구현 내용, 검증 증거, confluence의 판정 범위, 남은 미증명을 보고한다. 커밋은 만들지 않고 현재 worktree/branch와 변경 파일 목록을 함께 제시한다.
