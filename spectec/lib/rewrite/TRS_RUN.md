# Proof TRS 실행과 IL differential oracle

`run --trs`는 termination prover가 받는 무정렬 무조건 TRS를 직접 실행한다.
Analysis compile → 시작항의 정의 심볼 의존 slice → `Termination.prepare`의
`input.rules`를 그대로 사용한다. Maude 실행기의 보충 규칙은 추가하지 않는다.

```sh
# 저장소 루트. 중첩 worktree에서는 --root .를 명시한다.
TZ=Asia/Seoul opam exec --switch=spectecx -- dune build --root . -j 1 spectec/bin/main.exe
# P4 plugin을 포함한 설치 대상 빌드가 필요한 새 환경은 기존 launcher 절차를 따른다.
TZ=Asia/Seoul opam exec --switch=spectecx -- dune exec --root . --no-build -- \
  sh spectec/scripts/make-launcher.sh spectecx "$PWD/_build/default/spectec/bin/main.exe" > spectecx
chmod +x spectecx

# 명세 파일들을 기존 run과 같은 순서로 넘긴다.
./spectecx run --trs --p4 INPUT.p4 -i INCLUDE --check-p4 \
  --timeout 1 --max-states 10000 --trace-dir NEW_TRACE_DIR SPEC_FILES...
./spectecx run --trs --replay-trace NEW_TRACE_DIR/0000/match-0000.trace SPEC_FILES...
# raw 입력은 Maude META-TERM이 아닌 ground TRS 문법이다.
./spectecx run --trs --start '$id(bone)' tiny.spectec

# 독립 corpus 결과. 기존 native/structural 파일을 읽거나 덮어쓰지 않는다.
TZ=Asia/Seoul python3 check_diff_trs_p4.py --out NEW_RUN_DIR \
  --max-states 10000 --timeout 1 --chunk 3 --traces \
  -i INCLUDE INPUT1.p4 INPUT2.p4 INPUT3.p4
```

탐색은 모든 위치와 모든 매칭 규칙을 BFS로 열거한다. 반복 변수는 구조적으로
동일해야 하며 심볼은 이름과 arity로 구별한다. 원래 term 구조로만 방문 중복을
제거한다. gensym 이름·map 순서 canonicalization은 결과 IL 값 비교에만 적용한다.
`--max-states`는 시작항을 포함한다(기본 10,000). `--timeout`은 입력별 탐색 시간이며
0은 시간 제한 없음이다. 컴파일·interpreter·decode·trace 출력 시간은 포함하지 않는다.
corpus의 `--batch-timeout`은 이 단계들을 포함한 프로세스 전체 한도다.

관측값은 별개다:

- `MATCH_FOUND`: interpreter와 같은 값을 발견했다.
- `DIFFERENT_FOUND`: 다른 값을 발견했다. 같은 값도 함께 존재할 수 있다.
- `COMPLETE`: 도달 가능한 상태 그래프를 소진했다. 사이클이 있어도 가능하며 종료성 증명이 아니다.
- `STATE_LIMIT` / `TIME_LIMIT`: 탐색 미완료. 값의 부재나 다른 값의 부재를 결론내리지 않는다.
- `stuck`: 정의 심볼 또는 실패한 unraveling helper가 남은 정상형이다. 옆 분기의 성공을 막지 않는다.
- `decode error` / `interpreter error`: 비교 불가 원인을 분리한다. 부분 정의의 interpreter 실패도 오류로 보존한다.

종료 코드는 0(완료, 정상 결과 존재, 비교 시 일치 발견/차이·오류 없음),
1(차이·오류 또는 완료했지만 정상 결과 없음), 2(사용법), 3(그 외 탐색 미완료)이다.
배치는 1 > 3 > 0 순으로 합산한다. 일치 하나만 찾고 탐색이 중단되면 3이다.

`trs-summary` TSV 필드는 completion, match_found, different_found, value_forms,
stuck_forms, decode_errors, interpreter, visited, expanded, transitions,
search_seconds 순서다. 정상형 수는 원 term 수이며, canonicalization으로 같아지는
여러 정상형도 각각 센다. corpus는 입력 경로·프로세스 종료 코드·배치 wall 시간과
로그 경로를 추가한다. 배치 wall은 각 행에 반복되므로 합산하지 않는다.
`summary.json.wall_seconds`는 배치마다 한 번만 합산한다.

trace 디렉터리는 새 경로만 받는다. 입력별 `0000/`, `0001/` 아래에 시작항,
prover의 `proof.trs`, 원래 이름/변수를 보존한 `rules.tsv`, 각 정상형의 `.trace`를
저장한다. 규칙 ID/자식 위치는 0부터 시작하며 빈 위치는 root다. trace는 순서 있는
규칙 목록의 digest와 시작항·각 step·종료항을 담는다. 저장 직전에도 텍스트를 다시
읽어 재생한다. `--replay-trace`는 명세에서 같은 slice를 재생성하고 digest·매칭·
최종 항을 모두 확인한다. TPDB 심볼 철자와 내부 심볼 철자는 다를 수 있다.

## 2026-11-29 KST 검증

기준 `1e73f5bf4b3416b8284f626e7d33aefff74a0045`, worktree
`/root/spectec-core/.worktrees/rewrite-trs-run`, 미커밋 구현이다.
기존 AProVE 측정이 실행 중이므로 아래 시간은 성능 비교용 기준치가 아니다.
새 실험은 상태/시간을 작게 제한했고 AProVE/MFE 측정은 추가하지 않았다.

작은 hand-written TRS에서 반복 변수/arity, root와 내부 위치, 조건 실패 옆 성공,
서로 다른 정상형, 사이클, 시간/상태 한도, 일치 후 미완료, trace 변조/재생을 확인했다.
작은 실제 명세에서 `Pair(2)`의 출력 `[3; ""]`가 실제 IL interpreter와 일치했다.
실제 Maude로 같은 작은 명세의 native/structural 결과도 각각 MATCH였다.

```sh
TZ=Asia/Seoul opam exec --switch=spectecx -- dune runtest --root . -j 1 \
  spectec/test/rewrite spectec/test/cli
TZ=Asia/Seoul SPECTEC_TRS_MAUDE_TEST=/root/spectec-core/spectec/tools/maude/maude \
  opam exec --switch=spectecx -- dune exec --root . -j 1 \
  spectec/test/rewrite/test_trs_pipeline.exe
```

최종 빌드와 관련 Dune fmt alias, `git diff --check`, impty CTRS golden이 통과했다.
rewrite 테스트는 OCaml 실행기 7개와 Python 5개가 통과했고 CLI suite도 exit 0이었다.
실제 P4 trace를 CLI로 다시 재생한 결과는 `trace: REPLAYED (6 steps)`, exit 0,
wall 6.938초였다. 검증 로그는 `_test/trs-run/final-rewrite-cli.log`,
`build-format.log`, `p4-replay.stdout`, `p4-replay-command.json`, `impty-golden.diff`다.

소규모 P4 원자료: `_test/trs-run/p4-small-10000/`. 빈 파일,
`typedef bit<8> Byte;`, `action a() { ; }`를 이 순서로 실행했다.
한도는 상태 10,000, 탐색 1초, 배치 60초, chunk 3이었다.

| 입력 | IL | 탐색 종료 | 방문 / 전개 / 전이 | 탐색 초 | 일치 / 다른 값 |
|---|---|---|---|---:|---|
| empty | OK | STATE_LIMIT | 10000 / 3404 / 36389 | 0.504287 | true / false |
| typedef | OK | STATE_LIMIT | 10000 / 3410 / 36543 | 0.654073 | false / false |
| action | OK | STATE_LIMIT | 10000 / 3410 / 36543 | 0.619601 | false / false |

배치 wall 8.599939초, CLI 종료 코드 3, corpus 종료 코드 1(미완료 포함).
decode 오류 0, stuck 정상형 0. 빈 입력의 값 trace는 6단계이며 다른 값의 부재는 미증명이다.

선행 최소 입력 측정도 별도 파일에 보존했다. `p4-minimal-100`은 100상태 /
20전개 / 156전이 / 0.000277초, STATE_LIMIT, 값 미발견. 상태 한도만 10,000으로
늘린 `p4-minimal-10000`은 7827상태 / 2422전개 / 27126전이 / 1.000141초,
TIME_LIMIT이면서 MATCH_FOUND였다. 이 행들을 소규모 corpus 컬럼에 섞지 않았다.

실제 저장소 corpus 표본도 별도 배치로 실행했다:

```sh
TZ=Asia/Seoul PYTHONDONTWRITEBYTECODE=1 python3 check_diff_trs_p4.py \
  --out _test/trs-run/p4-corpus-10000 --max-states 10000 --timeout 1 \
  --batch-timeout 60 --chunk 3 -i spectec/testdata/interp/p4/p4c/includes \
  spectec/testdata/interp/p4/p4c/p4_16_samples/issue2342.p4 \
  spectec/testdata/interp/p4/p4c/p4_16_samples/issue951.p4 \
  spectec/testdata/interp/p4/p4c/p4_16_errors/issue1944.p4
```

이 배치는 wall 60.075116초에서 프로세스 timeout(124)이 났으며 입력별 stdout은
없었다. 세 행 모두 PROCESS_TIMEOUT, 탐색/IL/값 관측 필드는 `-`다. CLI가 끝에
출력하므로 어느 입력/단계가 시간을 썼는지는 이 로그만으로 알 수 없다.
위 생성 입력 3개의 STATE_LIMIT 수치와 합치지 않는다. 추가 재측정과 전체 corpus는
실행하지 않았다. 제한 중단은 번역 결함의 증거가 아니다.

최소 gensym 명세의 별도 증인:

```spectec
builtin dec $fresh_typeId : text
relation Fresh : nat |- text nat
  hint(input %0)
rule Fresh : nat |- $fresh_typeId 7
```

이 명세에서는 proof slice에 `cat` 규칙이 없으며 최종 항은 축약해
`tuple(tuple(cat("FRESH", "'"), 7), cat("FRESH", "'"))`이다. 실제 문자열은 구조적
char-list, 숫자는 이진 constructor다. 새 실행기는 decode 오류를 드러내고 테스트는
그 trace를 검증한다. decoder의 nested tuple/상태 분리는 별도로 완성된 literal term에
대해 검사했다. 이 검사는 rewrite 규칙을 추가한 실행이 아니다. proof 규칙/번역/명세를
바꾸는 수정은 보류했다.

## 남은 제한

전 위치 탐색은 작고 정상적인 P4에서도 빠르게 많은 상태를 만든다. 전체 corpus는
실행하지 않았다. 더 큰 한도나 다른 평가 전략은 별도 판단이 필요하며, 현재 구현은
전략을 제한하지 않는다. 한도는 협력적으로 검사하며 개별 구조 비교/치환·GC 중에는
즉시 선점되지 않는다. 메모리 바이트 수를 직접 제한하는 옵션은 없다.

독립 소스 리뷰에서 Critical/Important 발견은 없었다. 비차단 항목 두 개를 남겼다:
사용자 지정 `--spec-dir`의 특수 파일명/디렉터리 배치에서는 Python 정렬이 기존
파일 수집기의 컴포넌트 순회/leading-zero 동률 규칙과 다를 수 있다. CLI 배치 출력은
배치 종료 후 한 번에 나오므로 뒤 입력에서 process timeout이 나면 앞 입력의 완료
관측도 보존되지 않는다. 그 경우 배치 전체가 PROCESS_TIMEOUT이며 성공으로 집계하지
않는다. `--chunk 1`이면 이 손실 범위를 입력 하나로 제한할 수 있다.

## 변경 파일

- 실행 엔진/trace: `lib/rewrite/trs_run.ml/.mli`, `trs_trace.ml/.mli` (신규).
- 값 decoder/facade: `lib/rewrite/maude/of_maude.ml/.mli`, `lib/rewrite/rewrite.ml/.mli`.
- CLI: `lib/cli/rewrite/run_command.ml`, `trs_command.ml/.mli` (신규).
- corpus: 저장소 루트 `check_diff_trs_p4.py` (신규).
- 테스트: `test/rewrite/test_trs_run.ml`, `test_trs_pipeline.ml`, `test_trs_command.ml`,
  `test_trs_corpus.py`, `test/cli/rewrite-trs.t` (신규), `test/rewrite/dune`.
- 문서: `lib/rewrite/CORE_LOGIC.md`, `todo.md`, `TRS_RUN.md` (신규), 저장소 루트
  `docs/superpowers/plans/2026-11-29-rewrite-trs-run.md` (신규).
- 요청대로 원본 untracked `AGENTS.md`만 worktree로 복사했다. 원본의 paper/sweeps/
  .gitignore 변경은 복사·수정하지 않았다. 작업 중 원본에서 별도 AL 의미론 문서
  변경도 관측했으며 이를 worktree에 가져오거나 되돌리지 않았다.

`pipeline.ml`, `termination.ml`, `unravel.ml`, `translate/`, `specs/`의 diff는 없다.
