종료성 결과 감사 독립 검토

현재 회귀 재현: taskset -c 14,15,30,31 python3 -B -m unittest discover -s docs/research/2026-12-08-pre-fix-termination -p test_audit_run.py -v
테스트는 각자 /tmp temporary directory의 작은 artifact만 생성하며 solver를 실행하지 않는다.

initial-reproduction-results.json과 initial-fixture-generator.py는 첫 검토 시점의 반례 기록이다. 당시 auditor SHA는 review.json에 보존했다. 초기 generator는 당시 /tmp 경로를 기록한 provenance이며 현재 회귀 실행기는 test_audit_run.py다.
현재 검사 결과와 감사기·테스트 해시, 보증 범위의 제한은 review.json 및 tests.stderr에 보존한다.
