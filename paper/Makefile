export TZ := Asia/Seoul

LATEXMK ?= latexmk
LATEX_FLAGS := -pdf -interaction=nonstopmode -halt-on-error -file-line-error -outdir=build

.PHONY: all clean watch

all:
	$(LATEXMK) $(LATEX_FLAGS) main.tex

watch:
	$(LATEXMK) $(LATEX_FLAGS) -pvc -view=none main.tex

clean:
	$(LATEXMK) -C -outdir=build main.tex
