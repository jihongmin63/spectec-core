export TZ := Asia/Seoul

LATEXMK ?= latexmk
BUILD_DIR ?= build
EVALUATION_DATA ?= data/evaluation-2026-12-15-builtin-rules
LATEX_FLAGS := -pdf -interaction=nonstopmode -halt-on-error -file-line-error -outdir=$(BUILD_DIR)

.PHONY: all figures clean watch

all: figures
	$(LATEXMK) $(LATEX_FLAGS) main.tex

figures:
	python3 scripts/render_verification_figures.py --data $(EVALUATION_DATA)/termination
	python3 scripts/render_confluence_figures.py --data $(EVALUATION_DATA)/confluence
	python3 scripts/summarize_evaluation_scope.py --data $(EVALUATION_DATA)/termination
	python3 scripts/render_builtin_manuscript_statistics.py --data $(EVALUATION_DATA) --out $(EVALUATION_DATA)/manuscript-statistics.tex

watch:
	$(LATEXMK) $(LATEX_FLAGS) -pvc -view=none main.tex

clean:
	$(LATEXMK) -C -outdir=$(BUILD_DIR) main.tex
