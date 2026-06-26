# Maude Formal Environment setup

## Setup

The MFE is not checked into this repo (it carries its own license and is sizable).

1. Install Maude (the bridge reuses the local binary at `tools/maude/maude`, or
   `SPECTEC_MAUDE_BIN`, or `maude` on `PATH`).
2. Download the Maude Formal Environment from
   <https://maude.cs.illinois.edu/> (the MFE / Full Maude distribution).
3. Place its files in a directory whose **entry file is `full-maude.maude`** and
   which loads the CRC and ChC tools, then point the bridge at it by either:
   - placing it at `spectec/tools/mfe/` (the default lookup path), or
   - setting `SPECTEC_MFE_DIR=/path/to/mfe`, or
   - passing `--mfe-dir /path/to/mfe` (once the `verify` CLI is reintroduced).

If no MFE is found the bridge reports a clean `ERROR: MFE not found …` rather than
crashing.
