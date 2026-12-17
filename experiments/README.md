# 실험 결과 저장소 (브랜치 experiment-results)

P4 명세 검증 논문의 측정 결과와 측정 환경을 모아 두는 브랜치다.
- new-rewrite-paper d0171415에서 갈라졌다. 2026-12-12에 remeasure/69145b19에서 이름을 바꿨다.
- 커밋하는 것: 실행마다 결과, 설정, manifest(입력·도구·바이너리 sha256), 이벤트 로그, 하네스 코드 사본, README
- 원출력(작업별 raw.tsv, 로그, proofs, MFE 입력·출력)은 크기 때문에 서버에 두고, 아래 표에 위치를 적는다.
- 시각은 모두 KST다.

## 환경
- environment/servers.md: 두 서버의 하드웨어, OS, Java, 도구 해시 비교
- environment/original-server-tools-sha256.txt, original-server-natt-provenance.json

## 실험 목록

| # | 실험 | 기간 (KST) | 서버 | 번역기 | 상태 | 기록 | 원출력 |
|---|---|---|---|---|---|---|---|
| 1 | 종료성 30분 전수 (1020정의 × 6도구) | 11/25 15:36 – 12/06 00:44 | 원 | 2b913d6c (`146fa693`) | complete 6120/6120 | runs/termination-full-30m-20261125-153402; 논문 스냅샷 paper/data/2026-12-06-134552 | 원 서버 sweeps/termination-full-30m-20261125-153402 (14.6 GiB) |
| 2 | 합류성 direct CRC 전수 (1020정의 / 828 slice) | 12/10 16:27 – 12/12 07:25 | 원 | 289174eb (`e97b44fc`) | complete 828/828. 451작업은 #12로 다시 잰다 | runs/confluence-direct-30m-20261210-155810 (경고 259작업·YES 109는 mfe-warnings.tsv, 수정 전 논문 형식 스냅샷은 paper-snapshot-2026-12-12-143439) | 원 서버 sweeps/confluence-direct-30m-20261210-155810 (0.6 GiB) |
| 3 | 69145b19 변경 집합 (d3c94122 대비) | 12/10 19:16 – 19:25 | lambda10 | 69145b19 | 112 바뀜 | paper/data/remeasure-69145b19/changeset | changeset-raw.tar.gz `05be1f15…` |
| 4 | 69145b19 실행 일치 (P4 코퍼스 1568) | 12/10 19:37 – 20:08 | lambda10 | 69145b19 | 1239/1239 MATCH, 297/297 STUCK | …/validation | validation-raw.tar.gz `bbeefa9b…` |
| 5 | 69145b19 종료성 (112 × 6) | 12/10 20:10 – 12/11 10:04 | lambda10 | 69145b19 | 사용자 요청으로 중지, 171/672 | …/termination | termination-raw.tar.gz `9750d892…` |
| 6 | 69145b19 분석 입력 대조 | 12/11 10:16 – 10:19 | 원 | 69145b19 (`37896221`) | 112/112 같음 | …/inputcheck | 원 서버 archives/inputcheck-raw.tar.gz `58267cec…` |
| 7 | 69145b19 합류성 재측정 (112정의 / 68 slice) | 12/12 07:29 – 13:30 | 원 | 69145b19 (`37896221`) | complete, 68/68 TIMEOUT | …/confluence | 원 서버 archives/confluence-raw.tar.gz `0b12687f…` |
| 8 | 69145b19 종료성 part B (45 × 6) | 12/12 13:30 – 12/13 23:37 | 원 | 69145b19 (`37896221`) | complete 270/270 (YES 0, MAYBE 38, TIMEOUT 187, RL 45) | …/termination-part-b (A+B 합본 비교는 …/comparison-672-a67b6f90: 671/672 동일) | 원 서버 sweeps/remeasure-69145b19/termination-30m-part-b-20261212-133033 |
| 9 | 69145b19 종료성 part A (관계 67 × 6) | 12/11 13:21 – 12/13 21:46 | lambda10 | 69145b19 (`39914de4`) | complete 402/402 (11/25 측정과 402/402 동일) | …/termination-part-a (`a67b6f90` 병합) | lambda10 `/work/runs/remeasure-69145b19/archives/termination-part-a-raw.tar.gz` (`8f185d0c…`) |
| 10 | MFE 경고 YES 텍스트 `:=` 재검사 (109작업) | 12/12 14:29 – 15:52 | 원 | 289174eb 입력을 텍스트로 고침 | 짧은 94: YES 25 / MAYBE 69 (원래 입력 대조군 94/94 YES). 긴 15는 사용자 결정으로 중지(#12로 대체) | runs/mfe-warning-recheck-20261212-142944 | 원 서버 sweeps/mfe-warning-recheck-20261212-142944 (9.9 MiB) |
| 11 | `:=` 수정 번역기의 MFE 입력 대조 (828 slice) | 12/12 15:55 – 16:01 | 원 | 634eece0 (`7b449bc4`) | 451 바뀜(모두 `:=` 변환), 377 같음 | runs/confluence-matching-fix | 원 서버 sweeps/confluence-matching-fix |
| 12 | 합류성 재측정 (extern 제외 491정의 / 390 slice) | 12/13 23:38 – 12/14 22:49 | 원 | 634eece0 (`7b449bc4`) | complete 390/390 (YES 31, MAYBE 92, TIMEOUT 264, RL 3; 경고 0) | runs/confluence-matching-fix/confluence-direct-30m-20261213-extern-filtered | 원 서버 sweeps/confluence-matching-fix/confluence-direct-30m-20261213-extern-filtered |
| 13 | 종료성 32 GiB 기준 미확정 14건 단독 재측정 | 12/14 22:49 – 12/15 02:57 | 원 | 2b913d6c (`146fa693`) | complete 14/14 (YES 1, MAYBE 1, TIMEOUT 7, RL 5; ERROR 4→0) | runs/termination-32g-reruns | 원 서버 sweeps/termination-32g-reruns/run-20261214-224926 |
| 14 | 원본 명세 종료성 감사 런처 (856정의, 에이전트 검토) | 12/14 23:50 – 12/15 00:15 | 원 | - | complete 856/856 (논문 근거 아카이브는 `new-rewrite-paper`의 `paper/evidence/2026-12-14-source-termination-audit`) | runs/source-termination-audit-20261214 | 원 서버 sweeps/source-termination-audit-20261214 |
| 15 | Builtin 규칙 보강 종료성 재측정 (변경 72정의 × 6도구) | 12/15 15:55 – 12/16 18:21 | 원 | `db6aa40c` (`eefbd845`) | complete 432/432 (원 상태 YES 96, MAYBE 80, TIMEOUT 238, RL 18; `$write_bits_from_value` 최선 판정 YES→MAYBE) | runs/builtin-rules-20261215/termination | 원 서버 sweeps/builtin-rules-20261215/termination (1.2 GiB) |
| 16 | Builtin 규칙 보강 합류성 재측정 (변경 72정의 / 40 slice) | 12/16 18:21 – 12/16 20:51 | 원 | `db6aa40c` (`eefbd845`) | complete 40/40 (YES 10, MAYBE 5, TIMEOUT 25; 7정의 MAYBE→YES) | runs/builtin-rules-20261215/confluence | 원 서버 sweeps/builtin-rules-20261215/confluence (48 MiB) |
| 17 | Builtin 규칙 보강 실행 일치 (P4 코퍼스 1568) | 12/17 09:35 – 12/17 10:09 | 원 | `db6aa40c` (`eefbd845`) | 1239/1239 MATCH, 297/297 STUCK, 미해결 32 (#4와 전 프로그램 일치) | runs/validation-builtin-rules-20261217 | 원 서버 sweeps/validation-builtin-rules-20261217 (29 MiB; `bin/` 제외 전부 보관) |

`…`는 paper/data/remeasure-69145b19다.

원출력 위치:
- 3–5의 원출력은 lambda10의 `/work/runs/remeasure-69145b19/archives/`에 있다.
  - 사본이 원 서버 `/root/spectec-core/sweeps/remeasure-69145b19/archives/`(`changeset-raw.tar.gz`, `validation-raw.tar.gz`, `termination-raw.tar.gz`)에도 있다. sha256이 인계 값과 같음을 확인했다.
- 6–8의 원출력은 원 서버 `/root/spectec-core/sweeps/remeasure-69145b19/`에 있다.
- 논문(`new-rewrite-paper` `paper/data/evaluation-2026-12-15`)의 평가 모집단(extern 미지원 151정의 + 빈 관계 1정의 제외 = **868정의**) 숫자는 다음 조합으로 만든다:
  - 종료성: #1의 미변경 정의 + #8·#9의 69145b19 변경 정의 + #13의 32 GiB 단독 재측정 14건 (작업당 peak RSS ≥ 32 GiB는 `MEMORY_LIMIT`).
  - 합류성: #12의 390작업(491정의) + 입력이 바뀌지 않은 #2의 범위 내 376작업(377정의) (`runs/confluence-matching-fix/README.md`).
- 최신 논문 스냅샷(`new-rewrite-paper` `paper/data/evaluation-2026-12-15-builtin-rules`)은 위 868정의 스냅샷에서 `db6aa40c`로 입력이 바뀐 72정의(432 종료성 작업, 40 CRC 그룹)를 #15·#16으로 교체하고 나머지 796정의는 그대로 재사용한다.

## 그 밖의 기록
- paper/data/confluence-2026-12-07-204454: 12/05 정규화 재시도 합류성 측정의 진행 중 스냅샷(228/828)이다.
  - 원 실행 디렉터리(confluence-full-30m-20261205-153147)는 12/12에 원 서버에서 찾지 못했다.
- 다음 실행 디렉터리도 12/12에 원 서버에서 찾지 못했다(기록 없음):
  - stuckhead 보충 합류성(confluence-stuckhead-30m-20261208-173653)
  - reverted 종료성(termination-reverted-30m-20261209-172253)
- paper/evidence: 논문에 인용한 이전 증거 자료

## 스크립트
- scripts/collect_run_records.py: 실행 디렉터리에서 기록만 이 브랜치로 복사한다(원출력 제외, RAW.txt 작성).
- scripts/mfe_warnings.py: 합류성 실행의 작업별 Maude "used before it is bound" 경고를 표로 만든다.
  - Maude는 경고 문구 안에서 줄을 바꾼다. 처음 집계(228작업, YES 93)는 이 경우를 놓쳤고, 공백을 허용해 다시 셌다(12/12).
