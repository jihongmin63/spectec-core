# CONFident 자체 웹 직렬 실행 24건

실행 기간: 2026-11-29T15:39:23.837086+09:00 ~ 2026-11-29T16:10:47.957103+09:00 (KST). 모든 예산 120초. YES 7 / NO 7 / MAYBE 10. 명시적 최상위 TIMEOUT 0건, 300초 재시도 0건.

서비스 라벨은 현재 폼의 `CONFident v1.0`, 실제 서버 executable 버전/해시는 unknown이다. COPS `(CONDITIONTYPE JOIN)`을 제출했고 같은 규칙 AST의 ARI `(format CTRS join)`을 보존했다. 서비스 대조, 속성 probe, 반박 후보가 섞여 있으므로 이 숫자는 번역 성공률이 아니다. `N/A`는 독립 전체 원본 CR을 평가하지 않는 항목이다. 기대값은 수학적 논증이며 서비스 판정과 별개다.

| 번호·대상 | 원본 예상 | 타깃 예상 | 실제 | 초 | 증거·해석 |
|---|---|---|---|---:|---|
| [01-control-positive](web/01-control-positive/response.txt) · 서비스 대조 | YES | YES | YES | 22.712 | 새 번역 검증 아님 |
| [02-control-negative](web/02-control-negative/response.txt) · 서비스 대조 | NO | NO | NO | 20.695 | 새 번역 검증 아님 |
| [03-proof-split-narrow](web/03-proof-split-narrow/response.txt) · 증거 데이터 분리 | NO | NO | MAYBE | 136.912 | 좁은 바인더 |
| [04-proof-split-wide](web/04-proof-split-wide/response.txt) · 증거 데이터 분리 | YES | YES | MAYBE | 137.123 | 바인더 sort만 Val로 완화 |
| [05-frozen-p-positive](web/05-frozen-p-positive/response.txt) · 불변 코드 relational run | YES | YES | MAYBE | 135.892 | 재귀 B와 p 삭제 |
| [06-frozen-p-negative](web/06-frozen-p-negative/response.txt) · 불변 코드 relational run | NO | NO | MAYBE | 135.909 | p(d)→e 한 규칙 추가 |
| [07-profile-recursive-positive](web/07-profile-recursive-positive/response.txt) · profile 안정 fragment | YES | YES | YES | 0.591 | 모든 변수 LHS-bound |
| [08-profile-recursive-negative](web/08-profile-recursive-negative/response.txt) · profile 안정 fragment | NO | NO | NO | 1.146 | 열린 pb(Z_B) 포크 |
| [09-head-cover-unsound](web/09-head-cover-unsound/response.txt) · 유한 머리 전개 반례 | NO | YES | MAYBE | 126.114 | **반박 후보**. 추가변수 재귀 내부의 잘못된 sort 허용 |
| [10-profile-loss-unsound](web/10-profile-loss-unsound/response.txt) · 고정 라벨 반례 | NO | YES | YES | 1.123 | **반박 후보**. 원본 p(db) 막힘; 타깃 pa(db) 축약 |
| [11-env-binder-positive](web/11-env-binder-positive/response.txt) · 유한 환경 토큰 | YES | YES | MAYBE | 99.821 | 하나의 환경을 두 JOIN과 RHS가 공유 |
| [12-env-binder-negative](web/12-env-binder-negative/response.txt) · 유한 환경 토큰 | NO | NO | NO | 92.839 | start→bad 한 규칙 추가 |
| [13-zipper-positive](web/13-zipper-positive/response.txt) · 단항 ground zipper | YES | YES | MAYBE | 97.280 | 양쪽 문맥 및 kind 회복/소실 |
| [14-zipper-negative](web/14-zipper-negative/response.txt) · 단항 ground zipper | NO | NO | MAYBE | 75.077 | p→q 연결 제거 |
| [15-empty-open-positive](web/15-empty-open-positive/response.txt) · 빈 sort 열린 변수 | YES | YES | MAYBE | 135.865 | a→b로 열린 포크 연결 |
| [16-empty-open-negative](web/16-empty-open-negative/response.txt) · 빈 sort 열린 변수 | NO | NO | MAYBE | 135.660 | f(Z:S)→a,b |
| [17-id-distinct-probe](web/17-id-distinct-probe/response.txt) · 변수 ID 속성 probe | N/A | YES | YES | 21.855 | 원본 전체 CR의 검증 아님 |
| [18-id-same-probe](web/18-id-same-probe/response.txt) · 변수 ID 속성 probe | N/A | NO | NO | 20.765 | 한 ID만 바꿈; 원본 전체 CR의 검증 아님 |
| [19-compute-alone](web/19-compute-alone/response.txt) · 모듈 단독 대조 | N/A | YES | YES | 21.158 | 정적 규칙 없는 자체 JOIN 의미 |
| [20-static-alone](web/20-static-alone/response.txt) · 모듈 단독 대조 | N/A | YES | YES | 0.589 | 합집합은 D 음성과 기호 치환 동형 |
| [21-tensor-split-negative](web/21-tensor-split-negative/response.txt) · product JOIN 반례 | NO | YES | NO | 21.201 | **기대와 충돌 — 서비스 근거 감사 필요**. 한 JOIN으로 묶어도 split witness 가능 |
| [22-tensor-split-positive](web/22-tensor-split-positive/response.txt) · product JOIN 대조 | YES | YES | YES | 20.757 | b→c 한 규칙 추가 |
| [23-mutual-cycle-negative](web/23-mutual-cycle-negative/response.txt) · 유한 조건 유도 대조 | NO | NO | NO | 42.039 | 상호 조건 순환으로는 최초 발화 불가 |
| [24-mutual-cycle-positive](web/24-mutual-cycle-positive/response.txt) · 유한 조건 유도 대조 | YES | YES | NO | 21.366 | **기대와 충돌 — 서비스 근거 감사 필요**. c→d 한 규칙 추가 |

두 NO 충돌은 [service-discrepancies.md](service-discrepancies.md)에 유한 증인·원시 출력 행·내부 원인 추론을 분리해 기록했다. 실제 NO를 YES로 고쳐 집계하지 않았다. 타깃 기대값도 실측에 맞춰 변경하지 않았다.

MAYBE 10건은 5 또는 6바이트 응답만 반환했다. JOIN 규칙 echo나 상세 증명은 없으므로 내용 수용까지 확인했다고 주장하지 않는다. 경과가 120초를 넘은 MAYBE도 그대로 MAYBE이며 재시도하지 않았다. 20 static-alone은 무조건 규칙이므로 JOIN echo가 없는 YES다.

| 번호 | KST 시작 | KST 종료 | ARI · COPS · 요청 · 메타 |
|---|---|---|---|
| 01-control-positive | 2026-11-29T15:39:23.837086+09:00 | 2026-11-29T15:39:46.549206+09:00 | [ARI](web/01-control-positive/input.ari) · [COPS](web/01-control-positive/input.cops) · [요청](web/01-control-positive/request.json) · [결과/해시](web/01-control-positive/result.json) · [HTML](web/01-control-positive/response.html) |
| 02-control-negative | 2026-11-29T15:40:55.924047+09:00 | 2026-11-29T15:41:16.619674+09:00 | [ARI](web/02-control-negative/input.ari) · [COPS](web/02-control-negative/input.cops) · [요청](web/02-control-negative/request.json) · [결과/해시](web/02-control-negative/result.json) · [HTML](web/02-control-negative/response.html) |
| 03-proof-split-narrow | 2026-11-29T15:43:25.258290+09:00 | 2026-11-29T15:45:42.170518+09:00 | [ARI](web/03-proof-split-narrow/input.ari) · [COPS](web/03-proof-split-narrow/input.cops) · [요청](web/03-proof-split-narrow/request.json) · [결과/해시](web/03-proof-split-narrow/result.json) · [HTML](web/03-proof-split-narrow/response.html) |
| 04-proof-split-wide | 2026-11-29T15:45:53.651787+09:00 | 2026-11-29T15:48:10.775704+09:00 | [ARI](web/04-proof-split-wide/input.ari) · [COPS](web/04-proof-split-wide/input.cops) · [요청](web/04-proof-split-wide/request.json) · [결과/해시](web/04-proof-split-wide/result.json) · [HTML](web/04-proof-split-wide/response.html) |
| 05-frozen-p-positive | 2026-11-29T15:48:34.078971+09:00 | 2026-11-29T15:50:49.971113+09:00 | [ARI](web/05-frozen-p-positive/input.ari) · [COPS](web/05-frozen-p-positive/input.cops) · [요청](web/05-frozen-p-positive/request.json) · [결과/해시](web/05-frozen-p-positive/result.json) · [HTML](web/05-frozen-p-positive/response.html) |
| 06-frozen-p-negative | 2026-11-29T15:51:56.552048+09:00 | 2026-11-29T15:54:12.462325+09:00 | [ARI](web/06-frozen-p-negative/input.ari) · [COPS](web/06-frozen-p-negative/input.cops) · [요청](web/06-frozen-p-negative/request.json) · [결과/해시](web/06-frozen-p-negative/result.json) · [HTML](web/06-frozen-p-negative/response.html) |
| 07-profile-recursive-positive | 2026-11-29T15:54:12.463628+09:00 | 2026-11-29T15:54:13.054733+09:00 | [ARI](web/07-profile-recursive-positive/input.ari) · [COPS](web/07-profile-recursive-positive/input.cops) · [요청](web/07-profile-recursive-positive/request.json) · [결과/해시](web/07-profile-recursive-positive/result.json) · [HTML](web/07-profile-recursive-positive/response.html) |
| 08-profile-recursive-negative | 2026-11-29T15:54:13.055744+09:00 | 2026-11-29T15:54:14.202373+09:00 | [ARI](web/08-profile-recursive-negative/input.ari) · [COPS](web/08-profile-recursive-negative/input.cops) · [요청](web/08-profile-recursive-negative/request.json) · [결과/해시](web/08-profile-recursive-negative/result.json) · [HTML](web/08-profile-recursive-negative/response.html) |
| 09-head-cover-unsound | 2026-11-29T15:54:14.203677+09:00 | 2026-11-29T15:56:20.318156+09:00 | [ARI](web/09-head-cover-unsound/input.ari) · [COPS](web/09-head-cover-unsound/input.cops) · [요청](web/09-head-cover-unsound/request.json) · [결과/해시](web/09-head-cover-unsound/result.json) · [HTML](web/09-head-cover-unsound/response.html) |
| 10-profile-loss-unsound | 2026-11-29T15:56:20.319031+09:00 | 2026-11-29T15:56:21.442433+09:00 | [ARI](web/10-profile-loss-unsound/input.ari) · [COPS](web/10-profile-loss-unsound/input.cops) · [요청](web/10-profile-loss-unsound/request.json) · [결과/해시](web/10-profile-loss-unsound/result.json) · [HTML](web/10-profile-loss-unsound/response.html) |
| 11-env-binder-positive | 2026-11-29T15:56:21.443446+09:00 | 2026-11-29T15:58:01.264441+09:00 | [ARI](web/11-env-binder-positive/input.ari) · [COPS](web/11-env-binder-positive/input.cops) · [요청](web/11-env-binder-positive/request.json) · [결과/해시](web/11-env-binder-positive/result.json) · [HTML](web/11-env-binder-positive/response.html) |
| 12-env-binder-negative | 2026-11-29T15:58:01.265249+09:00 | 2026-11-29T15:59:34.104137+09:00 | [ARI](web/12-env-binder-negative/input.ari) · [COPS](web/12-env-binder-negative/input.cops) · [요청](web/12-env-binder-negative/request.json) · [결과/해시](web/12-env-binder-negative/result.json) · [HTML](web/12-env-binder-negative/response.html) |
| 13-zipper-positive | 2026-11-29T16:00:08.420860+09:00 | 2026-11-29T16:01:45.701518+09:00 | [ARI](web/13-zipper-positive/input.ari) · [COPS](web/13-zipper-positive/input.cops) · [요청](web/13-zipper-positive/request.json) · [결과/해시](web/13-zipper-positive/result.json) · [HTML](web/13-zipper-positive/response.html) |
| 14-zipper-negative | 2026-11-29T16:01:45.702178+09:00 | 2026-11-29T16:03:00.779713+09:00 | [ARI](web/14-zipper-negative/input.ari) · [COPS](web/14-zipper-negative/input.cops) · [요청](web/14-zipper-negative/request.json) · [결과/해시](web/14-zipper-negative/result.json) · [HTML](web/14-zipper-negative/response.html) |
| 15-empty-open-positive | 2026-11-29T16:03:00.780365+09:00 | 2026-11-29T16:05:16.645250+09:00 | [ARI](web/15-empty-open-positive/input.ari) · [COPS](web/15-empty-open-positive/input.cops) · [요청](web/15-empty-open-positive/request.json) · [결과/해시](web/15-empty-open-positive/result.json) · [HTML](web/15-empty-open-positive/response.html) |
| 16-empty-open-negative | 2026-11-29T16:05:16.645872+09:00 | 2026-11-29T16:07:32.306068+09:00 | [ARI](web/16-empty-open-negative/input.ari) · [COPS](web/16-empty-open-negative/input.cops) · [요청](web/16-empty-open-negative/request.json) · [결과/해시](web/16-empty-open-negative/result.json) · [HTML](web/16-empty-open-negative/response.html) |
| 17-id-distinct-probe | 2026-11-29T16:07:32.306716+09:00 | 2026-11-29T16:07:54.161512+09:00 | [ARI](web/17-id-distinct-probe/input.ari) · [COPS](web/17-id-distinct-probe/input.cops) · [요청](web/17-id-distinct-probe/request.json) · [결과/해시](web/17-id-distinct-probe/result.json) · [HTML](web/17-id-distinct-probe/response.html) |
| 18-id-same-probe | 2026-11-29T16:07:54.162402+09:00 | 2026-11-29T16:08:14.928235+09:00 | [ARI](web/18-id-same-probe/input.ari) · [COPS](web/18-id-same-probe/input.cops) · [요청](web/18-id-same-probe/request.json) · [결과/해시](web/18-id-same-probe/result.json) · [HTML](web/18-id-same-probe/response.html) |
| 19-compute-alone | 2026-11-29T16:08:40.839018+09:00 | 2026-11-29T16:09:01.998018+09:00 | [ARI](web/19-compute-alone/input.ari) · [COPS](web/19-compute-alone/input.cops) · [요청](web/19-compute-alone/request.json) · [결과/해시](web/19-compute-alone/result.json) · [HTML](web/19-compute-alone/response.html) |
| 20-static-alone | 2026-11-29T16:09:01.998769+09:00 | 2026-11-29T16:09:02.588297+09:00 | [ARI](web/20-static-alone/input.ari) · [COPS](web/20-static-alone/input.cops) · [요청](web/20-static-alone/request.json) · [결과/해시](web/20-static-alone/result.json) · [HTML](web/20-static-alone/response.html) |
| 21-tensor-split-negative | 2026-11-29T16:09:02.589045+09:00 | 2026-11-29T16:09:23.790688+09:00 | [ARI](web/21-tensor-split-negative/input.ari) · [COPS](web/21-tensor-split-negative/input.cops) · [요청](web/21-tensor-split-negative/request.json) · [결과/해시](web/21-tensor-split-negative/result.json) · [HTML](web/21-tensor-split-negative/response.html) |
| 22-tensor-split-positive | 2026-11-29T16:09:23.791767+09:00 | 2026-11-29T16:09:44.549639+09:00 | [ARI](web/22-tensor-split-positive/input.ari) · [COPS](web/22-tensor-split-positive/input.cops) · [요청](web/22-tensor-split-positive/request.json) · [결과/해시](web/22-tensor-split-positive/result.json) · [HTML](web/22-tensor-split-positive/response.html) |
| 23-mutual-cycle-negative | 2026-11-29T16:09:44.550365+09:00 | 2026-11-29T16:10:26.589926+09:00 | [ARI](web/23-mutual-cycle-negative/input.ari) · [COPS](web/23-mutual-cycle-negative/input.cops) · [요청](web/23-mutual-cycle-negative/request.json) · [결과/해시](web/23-mutual-cycle-negative/result.json) · [HTML](web/23-mutual-cycle-negative/response.html) |
| 24-mutual-cycle-positive | 2026-11-29T16:10:26.590625+09:00 | 2026-11-29T16:10:47.957103+09:00 | [ARI](web/24-mutual-cycle-positive/input.ari) · [COPS](web/24-mutual-cycle-positive/input.cops) · [요청](web/24-mutual-cycle-positive/request.json) · [결과/해시](web/24-mutual-cycle-positive/result.json) · [HTML](web/24-mutual-cycle-positive/response.html) |

각 result.json에는 입력 ARI/COPS SHA-256, 원시 HTML SHA-256, 서비스 라벨, 예산, HTTP 상태, 시작/종료 KST와 wall time이 있다. [validation.json](validation.json)은 이 필드들을 실제 파일과 대조하며, 요청 간 시간이 겹치지 않는지도 확인한다.

첫 두 control result.json의 explicit_timeout 필드는 본문의 Timeout 제목을 잘못 잡았던 초기 메타데이터다. 원시 결과를 덮어쓰지 않고 [timeout-field-correction.md](timeout-field-correction.md)와 validation의 audited_explicit_timeout=false로 정정했다. 최상위 verdict는 처음부터 YES/NO이며 재시도는 하지 않았다. [queue-launch-correction.md](queue-launch-correction.md)의 경로 오타는 외부 요청 전에 종료되어 실행 횟수에 영향이 없다.

기존 22회 측정은 이번 집계에 합치지 않았다. G finite-env는 D env-binder와 기호 치환으로 같으므로 합집합을 중복 실행하지 않았다. J의 명시적 kind 가드를 더한 frozen split은 A 계열로 분류했고 NOT-RUN이다. 모든 준비 입력을 일괄 스윕하지 않고 논증에서 구별된 24개 작은 대조만 수행했다.
