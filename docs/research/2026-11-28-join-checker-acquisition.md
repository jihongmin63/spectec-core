# JOIN 검사기 확보 조사 — 2026-11-28 KST

## 결론과 범위

사용자 지시: 검사기 확보를 진행하고, 바인더·kind 번역 해결은 이후 함께 논의한다.
공개 배포 경로를 확인했으나 **로컬 실행 가능한 JOIN 검사기를 확보하지 못했다**.
설치·로컬 smoke test·실제 검사기 어댑터 검증은 미완료다.
바인더·kind 번역, 기존 판정 수용 조건, 측정 TSV는 변경하지 않았다.
외부 서비스에 사용자 소스를 전송하거나 저자에게 메시지를 보내지 않았다.

이는 공개 배포본이 어디에도 없다는 증명이 아니다. 아래에서 확인한 경로에서는
사용 가능한 아카이브를 찾지 못했다는 보고다. 추가 검색보다 저자 또는 운영진이
제공하는 배포 링크/실행 파일 묶음이 다음 진행에 필요하다.

## 직접 확인한 경로

| 경로 | 관찰 | 판단 |
|---|---|---|
| [CO3 공식 페이지](https://www.lctrs.jp/tools/co3/) | HTTP 200. v2.0 소개와 ARIWeb 연결, 로컬 아카이브 링크 미발견 | 소개 페이지 접근 성공을 설치 성공으로 간주하지 않음 |
| [CO3 2026 설명서](https://project-coco.uibk.ac.at/2026/participants/papers/CO3.pdf) | v2.7, v2.2부터 JOIN 지원, 외부 도구 비의존 명시 | 요청할 버전은 v2.7 우선; 구버전 repius는 대체 불가 |
| [CONFident 공식 페이지](http://zenon.dsic.upv.es/confident/) | HTTP 200. 로컬 아카이브 링크 미발견 | HTTPS 웹 조회 실패와 실제 HTTP 접근 성공을 구분 |
| [CONFident 저자 공개 저장소](https://github.com/raulgut?tab=repositories) | API로 14개 확인. muterm-framework는 공용 프레임워크 모듈이며 CONFident 실행 배포본이 아님 | 빌드할 검사기 소스 확보로 기록하지 않음 |
| [CO3 관련 repius 공개 저장소](https://git.trs.css.i.nagoya-u.ac.jp/nishida/repius) | master/version-1.2a/version-1.3, tags/releases 모두 빈 목록. src/co3.ml의 진입점은 Some Oriented 검사와 CoCo 2014 주석 | JOIN 지원 2.2+로 사용할 수 없음 |
| [연구실 공개 프로젝트 API](https://git.trs.css.i.nagoya-u.ac.jp/api/v4/projects?simple=true&per_page=100) | 공개 28개 목록에서 새 CO3 배포 프로젝트 미발견 | 비공개 프로젝트 존재 여부는 조사하지 않음 |
| [CoCo 2026 제출 지침](https://project-coco.uibk.ac.at/2026/instructions.txt) | 대학 정책 변경으로 저자에게 StarExec 계정을 줄 수 없어 운영진에게 아카이브/공유 링크 제출 | 운영진이 실행 묶음을 받는 절차는 확인했으나 공개 다운로드 링크는 확보 못 함 |
| [StarExec Miami](https://starexec.acorn.miami.edu/starexec/secure/index.jsp) | HTTP 200 본문은 Login - StarExec | 인증된 접근·다운로드 없음 |
| [ARIWeb](https://ari-web.uibk.ac.at/) | 실행 폼과 도구 목록 제공. 공개 script.js의 download 함수는 텍스트 Blob 저장 | 원격 실행 기능을 로컬 바이너리 배포와 구분 |

보조 검색: GitHub 공개 저장소 검색, Zenodo, Docker Hub에서 식별 가능한
배포본을 찾지 못했다. Docker Hub는 각 검색의 첫 25개만 확인했다.
Zenodo의 CONFident 일반 검색은 동명/무관 결과가 섞였고, 제목 필터 재시도는
HTTP 400이었다. 따라서 이 검색들로 전체 아카이브의 부재를 주장하지 않는다.
CO3 + confluence 질의는 0건이었다.

조회 URL·응답 상태·본문 크기·SHA256·관찰은
[조사 기록 JSON](2026-11-28-join-checker-acquisition.json)에 있다.
개별 요청 시각은 기록하지 않았으며 JSON의 recorded_at은 KST 기록 시각이다.
본문 스냅샷은 이 세션의 `/tmp/join-tool-acquisition-20261128/`에 있고,
영구 증거로 의존하지 않는다. 원문 URL과 해시는 재조회 비교용이다.

## 다음 확보 경로

우선 CO3 v2.7 배포 묶음을 요청하는 것이 적절하다. 최신 설명서가 JOIN을
지원한다고 명시하고 외부 도구 의존성이 없어 CONFident보다 설치 검증 범위가
작을 것으로 예상되기 때문이다. 이는 실제 설치 비용을 측정한 결론은 아니다.

- CO3 담당: Naoki Nishida, `nishida@i.nagoya-u.ac.jp`.
  주소 출처는 위 2026 도구 설명서.
- 대안: CONFident 담당 Raúl Gutiérrez, `raul.gutierrez@upv.es`.
  주소 출처는 [2026 설명서](https://project-coco.uibk.ac.at/2026/participants/papers/CONFident.pdf).
- 요청 항목: Linux x86_64에서 로컬 실행할 수 있는 최신 JOIN 지원
  바이너리/소스와 의존성, 버전·체크섬·이용 조건, ARI CTRS join 입력 실행 명령,
  제한 시간 설정, 출력 판정 및 증거 형식.
- 대회용 `bin/starexec_run_*`가 포함된 아카이브도 가능하다.

이 항목들은 문의 준비 자료이며 **메일 초안이나 발송 기록이 아니다**.
외부 메시지 발송은 사용자가 명시적으로 지시한 뒤에만 진행한다.

## 확보 후 검증할 사항

1. 출처·버전·해시 및 실행 옵션을 기록하고 격리된 도구 디렉터리에 설치.
2. 작은 합류 YES 사례, 분명한 비합류 NO 사례, JOIN과 ORIENTED를 구별하는
   조건 사례, 추가 변수 증인으로 실제 지원 의미 확인.
3. 제한 시간·종료 코드·stdout/stderr·중간/최종 판정을 확인하고 기존
   `Join_checker`와 실행 규약의 차이를 정리. 의미 검증 전 YES 승격 금지.
4. 이 단계의 결과를 사용자에게 보고하고 바인더·kind 번역은 함께 논의.

이번에는 문서만 변경했으므로 코드 테스트를 다시 실행하지 않았다.
기존 테스트 통과 기록을 새 검사기 검증 증거로 재사용하지 않는다.
커밋·대형 측정은 수행하지 않았다.

## 후속 정정: 웹 실행 확보 — 2026-11-28 22:26 KST

위 조사는 로컬 배포본 확보에 한정한 결론이다. 사용자 지적에 따라 웹 실행을
실제로 시험했고, **웹 검사기는 사용할 수 있음**을 확인했다. 저자에게
배포본을 요청해야만 검사기 검증을 시작할 수 있다는 해석은 정정한다.
로컬 설치는 미완료지만 웹 실행 확보는 성공했다.

[ARIWeb](https://ari-web.uibk.ac.at/)의 `CR/2025/CTRS/CO3`와
`CR/2025/CTRS/CONFident`에 직접 작성한 작은 합성 JOIN 계를 보냈다.
실제 impty/P4 사양·슬라이스는 보내지 않았다. 공개 입력 폼과 동일한
`POST /job`, `property=CR`, `tool`, `problem`, `timeout=5`를 사용하고
6개 실행을 직렬 수행했다. 화면의 timeout 입력은 1–60초 범위다.
이는 표시된 제한이며 60초 경계의 서버 강제 동작은 시험하지 않았다.
도구 선택 경로의 2025는 서비스 라벨이고 바이너리 버전/해시는 아직 모른다.

| 합성 예제 | CO3 | CONFident |
|---|---|---|
| JOIN 조건으로 생긴 분기를 다시 합치는 합류 계 | YES (0.02s) | YES (2.10s) |
| `b→d←c`, `a→p if b↓c`, `a→q` 비합류 계 | MAYBE (0.02s) | NO (0.06s) |
| MFE 추가 변수 반례 `b→d if c↓Y; a→p if b↓d; a→q` | NO (0.02s) | NO (0.09s) |

시간은 서비스 표시값이며 HTTP 왕복시간과 다르다. 두 도구의 로그가
JOIN 조건을 읽은 것을 확인했다. 두 번째 예제는 b→*c로 잘못 해석하면
조건부 분기가 사라지므로 JOIN 의미를 구별한다. CO3의 MAYBE는 미증명이다.
CO3는 추가 변수 반례의 q/p 비결합 임계쌍을 출력했다.
처음 문법 확인 요청에서는 조건을 괄호로 한 번 더 감싼 입력이 syntax error로
거부됐다. 공식 ARI 문법대로 `(rule a b (= c c))` 형태로 고친 뒤 위 6개를
실행했다. 그 오류 요청은 성공 사례에 포함하지 않는다.

원시 입력·응답 HTML·도구 로그·실행 메타데이터·해시:
[ariweb-evidence](2026-11-28-ariweb-evidence/).
이 결과는 웹 도구의 작은 예제 실행 검증이며 원본 P4 전체의 합류성 증명이
아니다. 기존 CLI 외부 도구의 UNVERIFIED-TOOL 수용 정책은 바꾸지 않았다.
바인더·kind 번역은 사용자와 논의한 뒤 진행한다.
