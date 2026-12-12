# 측정 서버와 소프트웨어 환경

두 서버의 하드웨어는 같고, 소프트웨어(OS, glibc, Java 패치, 일부 도구 빌드)는 다르다.

| 항목 | 원 서버 | lambda10 |
|---|---|---|
| 호스트(컨테이너) | d8af7f18d0ae | d0b9b806ef52 |
| CPU | AMD Ryzen 9 9950X 16-Core, 논리 32 | 같음 |
| 메모리 | MemTotal 127011480 kB, cgroup 상한 96 GiB | MemTotal 127011464 kB, cgroup 상한 없음 |
| OS / 커널 | Ubuntu 26.04 LTS / Linux 6.17.0-41-generic | Ubuntu 24.04 계열 / Linux 6.17.0-41-generic |
| glibc | 2.43 | 2.39로 추정 (Ubuntu 24.04 기본값, 확인 안 함) |
| Java | OpenJDK 25.0.3+9-2-26.04.2 | OpenJDK 25.0.5.1+2-1~24.04.1 |
| OCaml (번역기 빌드) | 5.1.1 (opam 스위치 spectecx) | 5.1.1 |
| Maude / MFE | 3.5.1 `9dd4044e…` / crchc3u.maude `02b42f66…` | 같은 해시 |
| Python | 3.14.4 | 기록 없음 |

lambda10 쪽 주의:
- OS 버전은 Java 패키지 버전에서 추정했다.
- 원 서버의 NaTT.exe는 GLIBC_2.42 심볼을 요구하므로, glibc가 2.39라면 lambda10에서 돌지 않는다.
- 나머지 값은 `paper/data/remeasure-69145b19/termination/README.md`와 `toolchain-notes.txt`에서 가져왔다.

## 종료성 도구 (sha256 앞 12자리)

| 파일 | 원 서버 (= 논문 11/25 실행) | lambda10, 12/10 실행 |
|---|---|---|
| aprove.jar | 8b9ee0c9255c | 같음 |
| aprove/runme | 63051f36fece (`-Xss512m`) | cfb22cb2… (`-Xss` 없음) |
| NaTT.exe | da1e2caa3e7f (ver.2.3.3, 777ebc52, OCaml 5.1.1) | 7bda6e08… (opam NaTT 2.3) |
| natt++ | c2c3038abb21 | 같음 |
| mint | 36a41d3203c8 | 같음 |
| muterm | a588ed234471 | 같음 |
| nti.jar | e62e51055a60 | b7ca40d1… |
| z3 | e15df59f37c9 | z3 5.0.0 릴리스 |

- 12/11 분할(종료성 part A) 때 lambda10에 원 서버의 nti.jar, aprove/runme, z3를 보냈다(`to-lambda10-20261211.tar.gz`, `eea4bfd3…`).
- NaTT는 같은 소스로 다시 빌드하도록 지시했다.
- part A에서 실제로 쓴 해시는 그 결과 디렉터리의 README에 있다.

원 서버의 전체 목록:
- `original-server-tools-sha256.txt`: 도구, Java, Maude, MFE
- `original-server-natt-provenance.json`: NaTT 빌드 출처
