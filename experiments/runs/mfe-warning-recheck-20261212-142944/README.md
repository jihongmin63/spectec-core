# MFE 경고 YES 재검사: `t = X` 조건을 `X := t`로 고친 입력

- 대상 측정: sweeps/confluence-direct-30m-20261210-155810 (289174eb, direct CRC, 828작업). 읽기만 한다.
- 대상 작업: 판정이 YES이고 Maude 경고 "variable … is used before it is bound"가 붙은 **109작업**(109정의).
  - 경고 표: experiments/runs/confluence-direct-30m-20261210-155810/mfe-warnings.tsv (experiment-results 브랜치)
  - 처음 받은 집계(228작업, YES 93)는 경고 문구가 줄바꿈으로 끊긴 경우를 세지 못했다. 공백을 허용해 다시 세면 259작업, YES 109다(12/12 수정).
- 사용자 결정(2026-12-12): 경고 조건을 `:=`로 고친 입력으로 CRC를 다시 돌려, 판정이 같으면 YES로 센다.
  - 감시용 CPU 30,31, nice 19. 종료성 part B(termination-30m-part-b-20261212-133033)와 동시에 돈다.

## 입력 (inputs/)
- code/make_inputs.py가 만든다.
- original.maude: 측정 때 CLI가 Maude에 넣은 입력 그대로(attempt-*/proofs/<pid>/input.maude 사본)
- fixed.maude: 조건 `T1 = T2`에서 한쪽에 아직 묶이지 않은 변수가 있으면 `P := T`로 바꾼 것. 나머지 바이트는 같다.
  - P는 묶이지 않은 변수가 있는 쪽이고, T는 다른 쪽이다.
  - 묶임 판단은 Maude와 같이 왼쪽부터 한다. 등식 좌변과 `:=` 패턴이 변수를 묶는다.
  - P가 변수이거나 머리가 [ctor]일 때만 바꾼다. 그 밖의 경우는 실패로 보고한다(0건).
- 결과: 109작업, 바꾼 조건 438개, 실패 0.
  - 작업마다 바꾼 문장의 머리 집합이 Maude가 경고한 문장의 머리 집합과 같다(109/109).
- manifest.json: 작업별 원래 판정 시간, 최대 RSS, 입력 sha256. changes.tsv: 바꾼 조건별 전후.

## 실행기 (code/run_recheck.py)
- spectec CLI(289174eb lib/rewrite/mfe.ml `run_mfe`, `crc_verdict`, `chc_verdict`)와 같게 돈다.
  - 입력을 파일로 stdin에 넣는다. stdout과 stderr를 한 흐름으로 읽는다.
  - 첫 "MFE> " 뒤부터 검사 시간 1800초를 재고, 적재는 따로 240초를 준다.
  - "Coherence checking of " 뒤에 프롬프트가 200자 이어지면 끝낸다.
  - 판정은 공백을 정규화한 출력에서 읽는다.
- Maude와 MFE 파일 24개의 sha256이 측정 manifest와 같음을 12/12 14:2x에 확인했다.
- 메모리 가드:
  - cgroup과 host의 남은 메모리가 (원래 최대 RSS × 1.5 + 가드) 이상일 때만 작업을 시작한다.
  - 실행 중에 가드 아래로 떨어지면 그 작업을 끊고 다시 넣는다(GUARD_KILLED). 판정이 아니다.
- 스모크(smoke/): ConstDecl_eval, $lift_constantInitializerIR_as_initializer를 원래·고친 입력 둘 다 돌렸다.
  - 원래 입력은 둘 다 YES를 재현했다(경고 10, 7).
  - 고친 입력: ConstDecl_eval **MAYBE**, 다른 하나는 YES. 둘 다 경고 0.

## 실행
- full-fixed/ (14:33–14:40, stopped): 가드 18 GiB, 긴 작업부터.
  - nattpp가 메모리를 키우는 동안 가드가 긴 작업 3개를 끊어 손으로 멈췄다. 판정 기록 없음.
  - 실행기 v1 사본: code/run_recheck.v1.py
- fixed-short/ (14:40–): 가드 14 GiB, 회복 30 GiB, 원래 시간 60초 이하 94작업, 짧은 것부터.
  - 14 GiB는 종료성 감시가 반응하는 지점(reclaimable 제외 12 GiB, 원시 여유 약 7 GiB)보다 위다.
- 결과와 대조군은 아래에 이어 적는다.
  - complete 14:51:03. 94작업: **YES 25, MAYBE 69**, GUARD_KILLED 0. 고친 입력의 경고 94/94 모두 0.
- original-short/ (14:51–14:59:54, complete): 같은 94작업의 원래 입력(대조군), 같은 실행기·조건.
  - **94/94 YES**, 94/94 경고 있음. 따라서 판정 차이는 `=` → `:=` 변경 하나에서 나온다.
- MAYBE 69작업에 남은 쌍(ccp 194개): 46작업은 결정성 쌍만 남았다(양변이 조건으로 묶인 변수의 이름만 다름).
  23작업은 결과 배타(`none = some(…)`), `$bitstr-to-int` 정규화 분기 등 다른 유형이 섞여 있다.
- 원인: 289174eb lib/rewrite/maude/to_mfe.ml은 조건을 CTRS join 형태 `s = t`로 그대로 출력한다(주석상 의도).
  패턴 쪽에 새 변수가 있으면 Maude 기준 admissible하지 않은 모듈이 되고, CRC의 판정은 admissible 모듈을 전제한다.
- fixed-long/ (14:59:54–): 원래 시간 60초 초과 15작업, 고친 입력. code/chain_control_then_long.sh가 대조군 뒤에 이어 시작했다.
  - 15:49 stopped(stop.request). 실행기 v2는 CLI launcher의 `ulimit -s unlimited`를 따르지 않아 기본 8 MB 스택으로 돌았다.
    `$bin_eq`, `$bin_ne`, `$match_switchLabelIR_general`이 "Fatal error: stack overflow"로 ERROR가 됐다.
    nattpp 정점마다 가드가 다른 작업들을 끊었다(GUARD_KILLED 10건). 이 디렉터리의 판정은 쓰지 않는다.
  - 스택 넘침은 판정 대신 치명 오류로만 나타나므로, YES·MAYBE로 끝난 fixed-short/·original-short/ 판정에는 영향이 없다.
- 실행기 v3(code/run_recheck.py, v2 사본은 run_recheck.v2.py): `/bin/sh -c 'ulimit -s unlimited; exec …'`로 띄운다.
  - smoke-v3/: ConstDecl_eval 원래 YES(경고 10), 고친 입력 MAYBE(경고 0). v1과 같다.
- fixed-long-2/ (15:50–): 긴 15작업, 고친 입력, v3.
  - 15:52 stopped. 사용자 결정(12/12): 번역기 자체를 고쳐(to_mfe가 바인딩 조건을 `:=`로 출력) 영향 작업을 종료성 B 뒤 6슬롯으로 재측정한다.
    이 텍스트 재검사는 그 재측정으로 대체되며, 긴 15작업의 판정은 여기서 기록하지 않았다.
- 고친 번역기(sweeps/confluence-matching-fix/bin/spectec)의 출력은 inputs/*/fixed.maude와 바이트 단위로 같다(451/451 작업에서 확인, ../confluence-matching-fix/feeddiff).
