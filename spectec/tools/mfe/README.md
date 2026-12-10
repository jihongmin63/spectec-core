# Maude Formal Environment setup

The `verify confluence` command uses the Maude Formal Environment (MFE) to run
the Church-Rosser Checker (CRC) and Coherence Checker (ChC). Maude and MFE are
external dependencies and are not included in the repository.

## Install

1. Install Maude and place its executable at `spectec/tools/maude/maude`, or
   set `SPECTEC_MAUDE_BIN` to the executable path.
2. Obtain the Maude Formal Environment from <https://maude.cs.illinois.edu/>.
3. Place the distribution under `spectec/tools/mfe/`, with its loader at
   `spectec/tools/mfe/src/mfe.maude`, or set `SPECTEC_MFE_DIR` to the directory
   containing `src/mfe.maude`.

Keep the distribution's directory structure intact so that the loader can
find its Full Maude, CRC, and ChC components. Downloaded tools are ignored by
Git. A missing dependency is reported as an error.

## Run

From the repository root, list the available symbols and check one slice:

```sh
_build/default/spectec/bin/main.exe verify slice --list-symbols \
  spectec/specs/impty/base/spec.spectec
_build/default/spectec/bin/main.exe verify confluence --symbol '$lookup_id_type' \
  spectec/specs/impty/base/spec.spectec
```

Use `--symbol NAME` for selected definitions or `--all` for all definitions.
`--out FILE` records results for resumable runs. Use a new output file when
remeasuring a changed specification or implementation. `--timeout SECONDS`
bounds checking time; loading MFE has a separate allowance. Each slice is
checked once, as translated; `--normalize` retries an inconclusive slice through
the CRC normalization ladder. `verify slice --symbol NAME` prints the module the
checkers see.

`TIMEOUT` and `MAYBE` mean the property was not proved. The bridge API is
specified in [mfe.mli](../../lib/rewrite/mfe.mli).

Termination uses separate external prover adapters, without MFE. See
`main.exe verify termination --help` for supported tools and options, and
[the installer](../termination/install.py) for tool installation.
