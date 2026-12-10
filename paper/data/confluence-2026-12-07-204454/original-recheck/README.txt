Original-slice CRC recheck for the one retried YES in this snapshot (decision D3).
The CLI records only the retry's YES, so the original verdict was re-measured once,
without the normalization ladder, on 2026-12-07 at 20:58 KST, while the sweep was
running (pinned to the monitor CPUs 6,7,14,15,22,23,30,31 with nice 10; load 0.6 s, check 1.4 s).

- module.maude: the frozen translator's `rewrite --ctrs --symbol $callable_externMethod`
  output; its SHA-256 equals the run's slices.tsv entry (356f2556...).
- feed.maude: the frozen bridge's input (mfe.ml at 2b913d6c): load mfe.maude, module SPEC,
  then CRC and ChC checks. output.txt: the raw MFE output.
- crc_original.py: the script that produced these files (run from a scratch directory).
- recheck.tsv: CRC MAYBE (one determinacy critical pair: the same call bound to
  #blockKind# and blockKind), ChC YES.

Consistent with the frozen code: Mfe.upgrade promotes only MAYBE/TIMEOUT to YES, and
the retry ended within 4.4 s, so the original could not have been TIMEOUT or ERROR.
