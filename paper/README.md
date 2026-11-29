# 논문 원고

논문 작업 브랜치는 `rewrite_paper`입니다.
연구 스토리·핵심 주장·RQ와 영문 skeleton은 이 디렉터리의 LaTeX 파일에서 관리합니다.

## 파일

- [main.tex](main.tex): 제목, ACM 문서 설정, 절별 파일과 참고문헌 연결
- [sections/abstract.tex](sections/abstract.tex): 초록의 topic sentence
- [sections/introduction.tex](sections/introduction.tex): 연구 스토리와 핵심 RQ
- `sections/`의 나머지 파일: 절별 제목과 핵심 항목
- [figures/pipeline-overview.tex](figures/pipeline-overview.tex): 3.1절의 원래 번역·분석·실행 검증 도식
- [references.bib](references.bib): BibTeX 참고문헌
- [build/main.pdf](build/main.pdf): 빌드된 PDF

기존 서술형 본문을 비우고, 교수님과 논의할 skeleton으로 정리했습니다.
중심 질문은 기존 재작성 시스템 분석 도구가 실행 가능한 언어 명세에서 생성한 시스템의 종료성과
합류성을 어디까지 검증할 수 있는가입니다. 예산별 검증 비율을 평가하고,
분석 결과를 조사하여 명세에서 재현되는 버그도 보고합니다.
SpecTec은 계보와 공통 표기법에, SpecTecX는 이번 구현과 AL 입력에 사용합니다.
2.1절은 공통 표기법에서 문서·실행을 지원하는 SpecTec을 소개하고,
Wasm/P4의 실행 방식과 SpecTecX를 선택한 이유를 설명합니다. 2.3절은 새 검사기
개발 비용 때문에 기존 분석을 재사용한다는 동기를 먼저 제시하고, ASF+SDF와
rewriting-logic semantics·K의 계보 및 CTRS를 함께 소개합니다.
조건 평가를 포함한 operational termination과 합류성 설명은 간결하게 유지합니다.
3.2절의 AL→CTRS 번역 설명은 TODO로 남깁니다. Maude가 CTRS와 TRS를 모두 실행합니다.
3.3절은 재작성 시스템 분석을 위한 계산·적용조건의 명시화를 도입으로 삼습니다.
합류성과 종료성 각각에서 여러 분석이 활용하는 입력 표현, 필요한 변환,
정당성 근거를 연결하며, 특정 도구의 제약이나 모든 도구의 필수 요건으로 일반화하지 않습니다.
4장은 P4 명세의 평가를 다룹니다. 실험 설정, SpecTec 인터프리터를 정답지로 삼은
번역 실행 검증, 예산별 검증 비율, MAYBE·NO 조사에서 확인된 명세 버그를 다룹니다.
각 함수·관계의 분석 입력은 전이적으로 의존하는 정의까지 포함합니다.
버그 비율의 분모는 진단을 완료한 함수·관계이며, 여러 도구에서 같은 정의가
나와도 한 사례로 셉니다. 선정 이유와 미조사·진행 중인 사례를 구분하고,
이 비율을 전체 미검증 정의의 버그 비율로 일반화하지 않습니다.
실제 결과 수치는 미리 채우지 않습니다.
종료성 도구 6개와 합류성 도구 MFE CRC의 구성을 유지합니다.
종료성 비교는 문제·도구당 30분 상한 안에서 성공한 증명까지의 시간을 이용해
검증 비율을 제시하도록 서술합니다. 기존 IL 전수 측정은 그 고정 입력의 결과이며,
이를 AL 평가 결과로 재명명하지 않습니다.
5장 Discussion은 현재 SpecTecX 인터프리터의 첫 성공 선택·선택적 중복 성공 검사와
CTRS의 결과 일관성 분석을 구분하고, 실패·오류 처리의 차이와 이 표현을 택한 이유를
설명합니다. 실행 테스트만으로 일반적인 AL 의미 대응이 증명되지는 않습니다.
6.1절은 특화 자동 검사기와 논리 프레임워크·대화형 증명보조기를 구분합니다.
6.2절은 방법 설명을 반복하지 않고 기존 의미론 프레임워크와의 관계, 변환 정리의
적용 범위, 추가 합류성 도구로 확장할 때 필요한 근거를 다룹니다.
7장 결론은 제목만 남기고 비워 두었습니다.
본문은 현재형으로 방법을 설명하며, 미정인 측정 결과를 완료된 성과로 서술하지 않습니다.

## 빌드

TeX Live 또는 MiKTeX의 `acmart`, `ACM-Reference-Format`,
pdfLaTeX, BibTeX, `latexmk`가 필요합니다.

저장소 루트에서 실행합니다.

```sh
make -C paper
```

수정할 때마다 자동으로 다시 빌드하려면 다음 명령을 사용합니다.

```sh
make -C paper watch
```

출력과 보조 파일은 `paper/build/`에 모이며 Git에서 제외됩니다.
Overleaf에서는 이 디렉터리의 소스를 업로드하고 `main.tex`를 주 문서로 지정합니다.

## 형식

ACM 공식 `acmart` 클래스의 `acmsmall` 1단 형식을 사용합니다.
참고 원고 `/workspace/spec4pbt_paper/main.tex`와 같은
`acmsmall,screen,review,anonymous,nonacm` 옵션을 적용했습니다.
`manuscript`의 넓은 줄간격 대신 `acmsmall`의 기본 글자 크기·줄간격·판형을 사용하고,
`\raggedbottom`으로 절·목록 주변의 여백이 페이지 높이에 맞춰 늘어나지 않게 합니다.
`review`는 검토용 줄 번호를, `screen`은 색상 링크를 표시합니다.
`nonacm`은 초안에 임의의 학회·저작권 정보를 출력하지 않도록 하는 옵션이며,
`anonymous`는 저자 구성이 정해질 때까지 사용하는 임시 설정입니다.
제출처가 정해지면 해당 지침에 맞게 옵션과 메타데이터를 변경합니다.

PDF에는 절별 개요만 출력합니다. 정량적 성과와 결론은 평가가 확정된 뒤 작성합니다.
본문 인용과 참고문헌 출력은 연결되어 있습니다.
