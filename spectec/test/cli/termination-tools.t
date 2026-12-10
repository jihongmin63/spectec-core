The tool selector exports the format actually executed, records tool-specific
artifacts, and refuses to resume a different measurement in the same TSV.

  $ SPEC=../../specs/impty/base/spec.spectec
  $ spectec termination --tool nattpp --emit --symbol '$lookup_id_type' $SPEC 2>/dev/null | head -1
  (format TRS)
  $ spectec termination --tool ttt2 --emit --symbol '$lookup_id_type' $SPEC 2>/dev/null | head -1
  (VAR K_h K_query K_t__hd V_h V_t__hd __rest __rest0 crcv1 crcv2 iterbind_0 pair_lt_K_comma_V_gt x x0 x1 xs y)

  $ cat > ttt2fake <<'SH'
  > #!/bin/sh
  > printf 'YES\n'
  > printf 'proof from ttt2\n' >&2
  > SH
  $ chmod +x ttt2fake
  $ export SPECTEC_TTT2_BIN="$PWD/ttt2fake"
  $ spectec termination --tool ttt2 --budget 1 --symbol '$lookup_id_type' --proof-dir proofs --out rows.tsv $SPEC 2>/dev/null | cut -f2
  YES
  $ find proofs/ttt2 -name '*.trs' | wc -l
  1
  $ find proofs/ttt2 -name '*.stderr' | wc -l
  1
  $ test -s rows.tsv.identity

  $ cat > nattfake <<'SH'
  > #!/bin/sh
  > printf 'YES\n'
  > printf 'proof from nattpp\n' >&2
  > SH
  $ chmod +x nattfake
  $ export SPECTEC_NATTPP_BIN="$PWD/nattfake"
  $ spectec termination --tool nattpp --budget 1 --symbol '$lookup_id_type' --out rows.tsv $SPEC 2>&1 | grep -F 'resume identity differs' | sed 's/.*termination resume/termination resume/'
  termination resume identity differs: rows.tsv.identity
  $ spectec termination --tool ttt2 --budget 2 --symbol '$lookup_id_type' --out rows.tsv $SPEC 2>&1 | grep -F 'resume identity differs' | sed 's/.*termination resume/termination resume/'
  termination resume identity differs: rows.tsv.identity
  $ SPECTEC_TTT2_BIN=/no/such/ttt2 spectec termination --tool ttt2 --budget 1 --symbol '$lookup_id_type' $SPEC 2>/dev/null | cut -f2
  ERROR: tool binary not found: /no/such/ttt2

An unchanged failed row still makes a resumed CLI run fail.

  $ SPECTEC_TTT2_BIN=/no/such/ttt2 spectec termination --tool ttt2 --budget 1 --symbol '$lookup_id_type' --out missing.tsv $SPEC >/dev/null 2>/dev/null; echo $?
  1
  $ SPECTEC_TTT2_BIN=/no/such/ttt2 spectec termination --tool ttt2 --budget 1 --symbol '$lookup_id_type' --out missing.tsv $SPEC >/dev/null 2>/dev/null; echo $?
  1

The resume identity includes the solver NaTT++ resolves from PATH.

  $ printf '#!/bin/sh\necho YES\n' > nattfake
  $ chmod +x nattfake
  $ printf '#!/bin/sh\nexit 0\n' > z3
  $ chmod +x z3
  $ export PATH="$PWD:$PATH"
  $ SPECTEC_NATTPP_BIN="$PWD/nattfake" spectec termination --tool nattpp --budget 1 --symbol '$lookup_id_type' --out solver.tsv $SPEC >/dev/null 2>/dev/null; echo $?
  0
  $ printf '#!/bin/sh\nexit 1\n' > z3
  $ SPECTEC_NATTPP_BIN="$PWD/nattfake" spectec termination --tool nattpp --budget 1 --symbol '$lookup_id_type' --out solver.tsv $SPEC 2>&1 | grep -F 'resume identity differs' | sed 's/.*termination resume/termination resume/'
  termination resume identity differs: solver.tsv.identity

The resume identity includes libraries resolved for a TTT2 ELF.

  $ cp /bin/true ttt2elf
  $ printf 'library version one\n' > libdemo.so
  $ export TEST_LIB_PATH="$PWD/libdemo.so"
  $ cat > ldd <<'SH'
  > #!/bin/sh
  > printf 'libdemo.so => %s (0x1234)\n' "$TEST_LIB_PATH"
  > SH
  $ chmod +x ldd
  $ SPECTEC_TTT2_BIN="$PWD/ttt2elf" spectec termination --tool ttt2 --budget 1 --symbol '$lookup_id_type' --out library.tsv $SPEC >/dev/null 2>/dev/null; echo $?
  1
  $ printf 'library version two\n' > libdemo.so
  $ SPECTEC_TTT2_BIN="$PWD/ttt2elf" spectec termination --tool ttt2 --budget 1 --symbol '$lookup_id_type' --out library.tsv $SPEC 2>&1 | grep -F 'resume identity differs' | sed 's/.*termination resume/termination resume/'
  termination resume identity differs: library.tsv.identity
