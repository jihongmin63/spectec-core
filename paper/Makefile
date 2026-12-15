export TZ := Asia/Seoul

LATEXMK ?= latexmk
LATEX_FLAGS := -pdf -interaction=nonstopmode -halt-on-error -file-line-error -outdir=build

.PHONY: all figures clean watch

all: figures
	$(LATEXMK) $(LATEX_FLAGS) main.tex

figures:
	python3 scripts/render_verification_figures.py
	python3 scripts/render_confluence_figures.py
	python3 scripts/summarize_evaluation_scope.py

watch:
	$(LATEXMK) $(LATEX_FLAGS) -pvc -view=none main.tex

clean:
	$(LATEXMK) -C -outdir=build main.tex
