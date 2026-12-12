P4 전체 1020 심볼의 MFE 합류성(CRC)·정합성(ChC), 검사당 1800초.
원본 명세는 termination-full-30m-20261125-153402에서, 바이너리는 /root/spectec-core/_build/default/spectec/bin/main.exe에서 복사(SHA-256: manifest.json).
분석 슬라이스(rewrite --ctrs --symbol)가 바이트 단위로 같은 심볼은 한 작업: 828개 작업.
묶음: groups.json(대표 → 구성원), 슬라이스 해시: slices.tsv. CLI가 구성원을 =대표 복사 행으로 확인.
종료성 측정과 같은 6개 CPU 슬롯·메모리 감시(code/termination_full.py), 상한 없음.
정규화 재시도 없이(--no-normalize) 원 슬라이스 직접 판정만 기록.
MFE 원시 입출력은 capture_mfe.py 래퍼가 attempt-*/proofs/<pid>/ 아래에 보존.
작업 외부 제한 2400초 초과는 HARNESS_TIMEOUT. RESOURCE_LIMIT는 도구 판정이 아님.
진행: STATUS.txt / progress.json / results.tsv. 원본: tools/mfe/jobs/<index>/attempt-*/confluence.tsv.
중단: 루트에 stop.request 생성.

[2026-12-10T16:27:32+09:00] 종료성 측정과 nattpp 단독 재실행 종료 확인 후 자동 시작. 마감 2026-12-24T16:27:32+09:00.
