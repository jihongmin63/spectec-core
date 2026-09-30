# Rewriting verification tools

The `spectec.rewrite` library compiles elaborated IL into conditional rewriting
systems. The CLI provides Maude execution, confluence checks, termination
checks, and sufficient-completeness checks. External tools are installed
separately and are not included in the repository.

## Installation paths

| Tool | Default path from the repository root | Override |
|---|---|---|
| Maude | `spectec/tools/maude/maude` | `SPECTEC_MAUDE_BIN` or `--maude-bin` |
| Maude Formal Environment | `spectec/tools/mfe/`, containing `src/mfe.maude` | `SPECTEC_MFE_DIR` or `--mfe-dir` |
| AProVE WST runner | `spectec/tools/aprove/runme` | `SPECTEC_APROVE_BIN` or `--aprove-bin` |
| CETA-enabled Maude 2.7 | `spectec/tools/maude27-ceta/maude` | `SPECTEC_CETA_MAUDE_BIN` or `--ceta-maude-bin` |
| MFE 2.7.1 for SCC | `spectec/tools/mfe271/MFE-mfe-2.7.1/` | `SPECTEC_MFE271_DIR` or `--mfe271-dir` |

Obtain Maude from <https://github.com/maude-lang/Maude>, MFE from
<https://github.com/maude-team/MFE>, and AProVE from
<https://github.com/aprove-developers/aprove-releases>. SCC requires the
CETA-enabled Maude build with the `test-emptiness` hook.

The AProVE runner accepts an input file and a budget in seconds. For example,
with `aprove.jar` alongside the runner and Z3 on `PATH`:

```sh
#!/bin/sh
exec java -Xss512m -jar "$(dirname "$0")/aprove.jar" \
  -u cli -t "$2" -p plain -m wst "$1"
```

## Commands

Build with `opam exec --switch=spectecx -- dune build bin/main.exe` from
`spectec/`. The following commands use that directory as their working directory:

```sh
_build/default/bin/main.exe rewrite specs/impty/base/spec.spectec
_build/default/bin/main.exe rewrite --ctrs specs/impty/base/spec.spectec
_build/default/bin/main.exe confluence --all --timeout 60 \
  --out /tmp/confluence.tsv specs/impty/base/spec.spectec
_build/default/bin/main.exe termination --all --budget 20 \
  --out /tmp/termination.tsv specs/impty/base/spec.spectec
_build/default/bin/main.exe scc --all --timeout 60 \
  --out /tmp/scc.tsv specs/impty/base/spec.spectec
```

`run --imp FILE` executes impty programs. `run --p4 FILE -i INCLUDE_DIR`
typechecks P4 programs with Maude; `--check-p4` compares the decoded result
against the interpreter using the same loaded spec. Supply all of the spec's
`.spectec` files. Repeated program flags batch inputs in one Maude process.
`run --structural` uses the structural analysis surface for execution.

Analysis commands require `--symbol NAME` or `--all`. `rewrite --ctrs
--list-symbols --sizes` lists available roots and their dependency-slice sizes.
`termination --emit --symbol NAME` exports the TRS without invoking AProVE.

## Interpreting results

The confluence command invokes MFE's Church-Rosser and coherence checkers.
`--crc-normalize` retries inconclusive results using guarded normalization;
only justified successful retries upgrade the original result.

Termination first checks the unraveled structural TRS, then can retry open
dependency-graph children, an integer model, and a list-length model. The output
records the path, verdict, budget attempts, and elapsed times. An `itrs` or
`itrs-lengths` YES is a proof about that model and must be distinguished from a
structural TRS proof. `--no-integer-retry` disables both model retries.

TIMEOUT and MAYBE mean unproven. A structural TRS NO requires investigation
because dropping sorts over-approximates the source system. SCC results also
report the fidelity and domain of the analyzed approximation.

Sweeps resume from `--out` and skip recorded symbols. Use a new output file for
a new measurement. Run expensive measurements serially, record tool versions
and the source revision, and keep results outside the source tree. For deeply
nested terms, run the tools with `ulimit -s unlimited`.
