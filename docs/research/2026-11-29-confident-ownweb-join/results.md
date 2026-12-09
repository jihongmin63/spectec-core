# 자체 웹 실행 결과

모든 시간은 HTTP wall time이며 서버 CPU 시간이 아니다. 예산 120초. 원시 최상위 판정만 집계한다.

| 입력 | 판정 | 초 | JOIN 출력 | 입력/원시 응답 |
|---|---|---:|---|---|
| service-control-join-positive | YES | 22.463 | 확인 | [ARI](service-control-join-positive.ari) · [COPS](service-control-join-positive.cops) · [응답](service-control-join-positive-120.txt) |
| service-control-join-negative | NO | 21.230 | 확인 | [ARI](service-control-join-negative.ari) · [COPS](service-control-join-negative.cops) · [응답](service-control-join-negative-120.txt) |
| split-negative-unfolded | MAYBE | 128.727 | 미확인 | [ARI](split-negative-unfolded.ari) · [COPS](split-negative-unfolded.cops) · [응답](split-negative-unfolded-120.txt) |
| split-positive-unfolded | YES | 94.958 | 확인 | [ARI](split-positive-unfolded.ari) · [COPS](split-positive-unfolded.cops) · [응답](split-positive-unfolded-120.txt) |
| split-negative-unfolded-pruned | NO | 63.812 | 확인 | [ARI](split-negative-unfolded-pruned.ari) · [COPS](split-negative-unfolded-pruned.cops) · [응답](split-negative-unfolded-pruned-120.txt) |
| split-positive-unfolded-pruned | YES | 64.337 | 확인 | [ARI](split-positive-unfolded-pruned.ari) · [COPS](split-positive-unfolded-pruned.cops) · [응답](split-positive-unfolded-pruned-120.txt) |
| boundaries-all-valid | NO | 29.274 | 확인 | [ARI](boundaries-all-valid.ari) · [COPS](boundaries-all-valid.cops) · [응답](boundaries-all-valid-120.txt) |
| boundaries-any-invalid | MAYBE | 134.954 | 미확인 | [ARI](boundaries-any-invalid.ari) · [COPS](boundaries-any-invalid.cops) · [응답](boundaries-any-invalid-120.txt) |
| binder-control-positive-unfolded | MAYBE | 126.451 | 미확인 | [ARI](binder-control-positive-unfolded.ari) · [COPS](binder-control-positive-unfolded.cops) · [응답](binder-control-positive-unfolded-120.txt) |
| binder-control-negative-unfolded | NO | 105.676 | 확인 | [ARI](binder-control-negative-unfolded.ari) · [COPS](binder-control-negative-unfolded.cops) · [응답](binder-control-negative-unfolded-120.txt) |
| finite-binder-positive | YES | 20.879 | 확인 | [ARI](finite-binder-positive.ari) · [COPS](finite-binder-positive.cops) · [응답](finite-binder-positive-120.txt) |
| finite-binder-negative | NO | 21.187 | 확인 | [ARI](finite-binder-negative.ari) · [COPS](finite-binder-negative.cops) · [응답](finite-binder-negative-120.txt) |
| finite-repeated-blocked | YES | 42.027 | 확인 | [ARI](finite-repeated-blocked.ari) · [COPS](finite-repeated-blocked.cops) · [응답](finite-repeated-blocked-120.txt) |
| finite-repeated-enabled | NO | 21.290 | 확인 | [ARI](finite-repeated-enabled.ari) · [COPS](finite-repeated-enabled.cops) · [응답](finite-repeated-enabled-120.txt) |
| boundaries-p-invalid | MAYBE | 126.947 | 미확인 | [ARI](boundaries-p-invalid.ari) · [COPS](boundaries-p-invalid.cops) · [응답](boundaries-p-invalid-120.txt) |
| boundaries-kind-invalid | YES | 97.902 | 확인 | [ARI](boundaries-kind-invalid.ari) · [COPS](boundaries-kind-invalid.cops) · [응답](boundaries-kind-invalid-120.txt) |
| boundaries-p-invalid-pruned | MAYBE | 126.016 | 미확인 | [ARI](boundaries-p-invalid-pruned.ari) · [COPS](boundaries-p-invalid-pruned.cops) · [응답](boundaries-p-invalid-pruned-120.txt) |
| p-open-positive-specialized | MAYBE | 136.649 | 미확인 | [ARI](p-open-positive-specialized.ari) · [COPS](p-open-positive-specialized.cops) · [응답](p-open-positive-specialized-120.txt) |
| empty-open-negative-specialized | NO | 44.112 | 확인 | [ARI](empty-open-negative-specialized.ari) · [COPS](empty-open-negative-specialized.cops) · [응답](empty-open-negative-specialized-120.txt) |
| kind-positive-specialized | MAYBE | 122.894 | 미확인 | [ARI](kind-positive-specialized.ari) · [COPS](kind-positive-specialized.cops) · [응답](kind-positive-specialized-120.txt) |
| boundaries-p-sort-id-invalid | YES | 68.726 | 확인 | [ARI](boundaries-p-sort-id-invalid.ari) · [COPS](boundaries-p-sort-id-invalid.cops) · [응답](boundaries-p-sort-id-invalid-120.txt) |
| boundaries-p-aux-invalid | YES | 88.267 | 확인 | [ARI](boundaries-p-aux-invalid.ari) · [COPS](boundaries-p-aux-invalid.cops) · [응답](boundaries-p-aux-invalid-120.txt) |

`boundaries-all-valid`의 기대 판정 NO는 정상 질의 8개의 성립을 보여주는 probe 포크다. 다른 NO와 의미가 다르다.
`boundaries-*-invalid`의 기대 판정은 YES다. MAYBE는 해당 금지 질의의 차단을 확인하지 못한 것이다.

기존 파일 411개 SHA-256 동일, 입력 쌍 31개 규칙 AST 동일, 실행 22회 직렬.

## 작성했지만 외부 미실행인 입력

`branches-negative-specialized`, `branches-positive-specialized`, `finite-split-negative`, `finite-split-positive`, `repeated-isolated-blocked`, `repeated-isolated-enabled`, `repeated-negative-unfolded`, `split-negative-closed-branch`, `split-positive-closed-branch`
