# 실행 일치: 인터프리터 대 실행용 CTRS (69145b19, P4 코퍼스 전체)

- 시작: 2026-12-10T19:37:00+09:00 (KST) · 종료: 2026-12-10T20:08:53+09:00 (31분 53초, exit 0). 다른 측정과 겹치지 않게 단독으로 실행했다.
- 서버: d0b9b806ef52 (Docker 컨테이너) · AMD Ryzen 9 9950X 16-Core Processor · 논리 코어 32 · 메모리 121 GiB (MemTotal 127011464 kB) · Linux 6.17.0-41-generic
- 하네스: `eval/validation/check_diff_p4.sh` (new-rewrite-paper d0171415, 별도 worktree `/work/wt-nrp`). 설정은 기본값 그대로: ITIMEOUT 300, BATCH_TIMEOUT 1800, CHUNK 30, RESCHUNK 20.
- EXE: `/work/runs/remeasure-69145b19/bin/spectecx-69145b19` (69145b19 고정 빌드를 실행하는 launcher)
- BIN: 69145b19 빌드, sha256 `39914de4c71c562477eed0acfed1a04b308b181627f5d652f15c60fc52f71c60` (summary.json의 binary_sha256과 같다)
- 명세: `spectec/specs/p4`. summary.json의 spec_tree_sha256 `3e599321…`은 논문 metadata의 spec_sha256과 같다.
- Maude 3.5.1 (sha256 9dd4044e…). 하네스가 `/work/wt-nrp`에서 돌기 때문에 `SPECTEC_MAUDE_BIN=/work/wt-nr69/spectec/tools/maude/maude`로 지정했다.
- 변경 집합 크기(참고): 112. 자세한 내용은 ../changeset/

## 결과 (summary.json)

| 구분 | 검사 | 일치 | 비고 |
|---|---|---|---|
| 인터프리터 통과(값 비교) | 1239 | **1239** (MATCH) | MISMATCH 0, Maude STUCK/TIMEOUT/ERROR 0 |
| 통상 거부 | 297 | **297** (Maude STUCK) | Maude OK(불일치) 0, TIMEOUT 0, ERROR 0 |
| 인터프리터 미해결 | 32 | – | TIMEOUT 2, PARSE_ERROR 29, ERROR 1. 거부로 세지 않음 |

코퍼스는 1568개 프로그램(p4_16_samples 1258, p4_16_errors 310)이다. 교차표는 status-crosstab.tsv에 있다.

미해결 프로그램:
- `p4_16_errors/issue1944.p4`: 인터프리터 TIMEOUT(300초), Maude OK. 이전 기록의 알려진 soundness 사례다.
- `p4_16_errors/width_e.p4`: 인터프리터 TIMEOUT(300초), Maude ERROR
- `p4_16_errors/init-entries-error3-bmv2.p4`: 인터프리터 ERROR, Maude STUCK
- PARSE_ERROR 29개(errors 28, samples 1): 모두 Maude ERROR

## 주의
- summary.json의 `git_commit`은 `d0171415…`(하네스·명세 worktree의 HEAD)다. 하네스가 자기 저장소의 HEAD를 기록하기 때문이다. 실행한 바이너리는 69145b19이고(binary_sha256로 확인), d0171415와 69145b19 사이에 명세·테스트 코퍼스 차이는 없다(`git diff d0171415 69145b19 -- spectec/specs spectec/testdata` 비어 있음).
- 커밋 메시지가 말하는 "인터프리터는 통과하지만 실행이 멈추던 15개 프로그램"을 d3c94122 실행과 대조하지는 않았다. 이번 실행에서는 인터프리터 통과 1239개가 모두 MATCH다.

## 파일
summary.json, joint.tsv(프로그램별 공동 기록), interp.tsv, maude.tsv, match.tsv, corpus.txt, run.log, env.txt,
started_at.txt, finished_at.txt, exit_code.txt, status-crosstab.tsv, binaries-sha256.txt, tools-sha256.txt, scripts/run_validation.sh

## 원출력 보관(서버)
`/work/runs/remeasure-69145b19/archives/validation-raw.tar.gz` sha256 `bbeefa9b2a64e2a271469d095c3bb447146c96b0209fd9142c7702f4dd3370f6` (48 KB, 실행 디렉터리 전체).
하네스가 프로그램별 원출력을 지우기 때문에(임시 디렉터리), 보관 대상은 위 표와 로그뿐이다.
