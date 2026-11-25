# 논문 원고

논문 작업 브랜치는 `rewrite_paper`입니다.
연구 스토리·핵심 주장·RQ와 작성 원칙은
[기획 메모](../PAPER_OUTLINE.md)에 남기고, 영문 본문은 이 디렉터리에서 관리합니다.

## 파일

- [main.tex](main.tex): 제목, ACM 문서 설정, 절별 파일과 참고문헌 연결
- [sections/introduction.tex](sections/introduction.tex): Introduction
- [sections/background.tex](sections/background.tex): Background and Scope
- `sections/`의 나머지 파일: 후속 절의 제목과 작성 메모
- [references.bib](references.bib): BibTeX 참고문헌
- [build/main.pdf](build/main.pdf): 빌드된 PDF

현재 본문은 Introduction과 Background까지 작성되어 있습니다.
기존 본문을 옮기면서 절 번호를 자동 참조로, 웹 링크 인용을 BibTeX 인용으로 바꿨습니다.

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

ACM 공식 `acmart` 클래스의 `sigconf` 2단 형식을 사용합니다.
`nonacm`은 초안에 임의의 학회·저작권 정보를 출력하지 않도록 하는 옵션이며,
`anonymous`는 저자 구성이 정해질 때까지 사용하는 임시 설정입니다.
제출처가 정해지면 해당 지침에 맞게 옵션과 메타데이터를 변경합니다.

초록은 아직 작성하지 않았습니다. Topic sentence에는 별도 굵은 표시를 넣지 않았습니다.
