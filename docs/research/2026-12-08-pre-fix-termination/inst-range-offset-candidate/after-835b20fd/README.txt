실제835b20fd 수정 후 native 증인 — 독립 후속 실험

결과
원 commit 835b20fd96dbeef584710e9236ab303cd139a0b4 전체 소스를 git archive로 추출했다.
원본3066파일은 수정하지 않았고, 같은 source/API를 링크하는 별도 spectec/replay_after
call-only harness만 추가했다. 실제 after 명세는81파일이다(before는79).

입력                           default 결과       check_determinism=true 결과
8W171 [ D3 : D1 ]               3 w 5              3 w 5
8W171 [ D3 +: D1 ]              1 w 1              1 w 1

네 실행 모두 전체 명세 elaboration 성공, empty store 반환, exit0, stderr empty였다.
각0.154–0.156초. range.spectec는 before first-match-v3.spectec와 byte-identical이다.
offset 입력은 source grammar에 맞는 '+:'와 BIT<1> 결과 note를 사용했다.
원본 규칙을 삭제·필터링하거나 패치해서 특정 branch를 강제하지 않았다.

단일 적용의 근거
실제835의 lib/interp/interp.mli:18–20은 check_determinism=true일 때 여러 성공을
출력이 같더라도 거부한다고 명시한다. eval_il/attempt.ml:17–31의 choice_unique는
첫 성공 뒤 다른 성공을 만나면 Overlapping을 반환한다. eval_il/interp.ml:212–220은
이를 실행 오류로 처리한다. after-contract-evidence.txt에 원문·행·SHA를 보존했다.
따라서 det 성공은 실행한 이 입력에서 ordinary rule의 중복 성공을 발견하지 않았다는 증거다.
실제 수정 후 7.04-inst-expression.spectec:264의 range는 ':',271의 offset은 '+:'이다.
offset head 자체가 range의 ':' 입력에 맞지 않는다. 전체 입력에 대한 합류성이나 종료성 증명이 아니다.

수정 전과의 비교 한계
before8b5에는 -det API/옵션이 없었다. before의 근거는 두 source head, 공통 literal
premise/helper의 실제 성공, 그리고 같은 source-valid ground 입력에서 원 TRS의 서로 다른
정상형으로 가는 두 유한 경로이다. 기본 before interpreter도 range3:1에서3W5를 반환하므로
기본 반환값 자체가 before/after에 달라진다고 주장하지 않는다.
이번 before/after는 실제 두 역사 환경을 사용했다. 명세 파일 수, interpreter API와 다른 원문
변경도 동반되므로 단일변수 통제 실험으로 기술하지 않는다. 두 source head의 ':'/'+:' 분리는
실제 git diff로 직접 확인했고 after det의 구체 성공을 추가했다.
전체 P4 프로그램에서 동일 typed IR를 생성하는 typecheck 증인은 아직 없으며,
새 원명세 결함의 최종 분류·집계는 부모 검토 대기이다.

실제 after TRS를 생성하지 않은 이유
이835 commit에는 lib/rewrite, termination, unravel 라이브러리가 전혀 없다.
다른 시점 translator를 이식하거나 합성 TRS를 만들지 않았다. 부모 지시에 따라 after TRS
생성은 이번 후속 범위에서 보류했다. after-manifest.json의 translator 필드에 명시했다.
원본 dune-project도 archive 최상위에 있어 --root는 spectec 하위가 아닌 실제 project
루트를 사용했다. 원본 설정 파일을 이동·복사·수정하지 않았다.

빌드와 공유 자원 기록
TZ=Asia/Seoul, taskset -c14,15,30,31, dune-j2, --ignore-promoted-rules.
실제 빌드: 2026-12-08 19:22:32.900–19:22:40.416 KST,7.52초,exit0.
0.25초 간격30샘플의 aggregate process-tree RSS peak386801664bytes(약369MiB).
공유 페이지가 중복 집계될 수 있는 샘플 값이다. /usr/bin/time -v의 maximum RSS는
228812KiB(약223MiB), user10.26s/system3.42s. 스왑0.
관측한 모든 child affinity는14,15,30,31안에 있었다. 최소 system MemAvailable75853364KiB.
build-memory.jsonl 및 build-time.txt에 원시 관측을 보존했다.
첫 시도는 PATH에 dune이 없어127로 끝났고 컴파일하지 않았다. attempt1-*에 실패를 보존한 뒤
기존 opam spectecx switch의 dune3.24.0/OCaml5.1.1로 빌드했다. 설치·업그레이드는 없었다.

독립 manifest/검증
실행 전 after-manifest.json SHA:
17c595ba19aef1456e5e90b08ced8dec2c2d66f78351d10475f46595a4a1c88c
source commit/archive·원본파일·명세81·native builtin·interpreter·harness·실행기·입력·모드·상한을 고정했다.
원본3066파일, phase1생성물54개, before보호파일89개 모두 SHA 불변을 확인했다.
verification.json의3344개 검사 통과. solver 실행0, 기존 archive/driver/config/manifest/inputs 수정0.
새 실행기 SHA:
9da56e0db8e1597116750739a037e959a9dfcf8f8fab90c617492a4761e668b4

파일
original-source-before.json: git archive 직후 원본3066개SHA.
build-contract/result.json,build-*.txt/jsonl,attempt1-*:빌드 argv/관측/호환성기록.
after-manifest.json: 실행 전 독립 고정 계약.
range.spectec,offset.spectec,각 default/det stdout/stderr,native-results.json:실제 호출 결과.
after-contract-evidence.txt:실제 unique-choice API/구현과 수정된 source head.
verification.json:최종독립검증. artifact-hashes.json/completion-manifest.json:산출물동결.

재검증 명령(새 native/solver 실행 없음)
TZ=Asia/Seoul taskset -c 14,15,30,31 python3 docs/research/2026-12-08-pre-fix-termination/inst-range-offset-candidate/after-835b20fd/verify_after.py
