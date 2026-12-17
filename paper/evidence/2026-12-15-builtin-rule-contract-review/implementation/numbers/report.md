# Numeric builtin implementation and semantic evidence

Task 1 implements all eight numeric rewrite heads in `builtin_numbers.ml` and registers the four previously absent P4 interpreter entries in `ints.ml` and `numerics.ml`. The registered `max_int`, `bits_to_int_unsigned`, `bits_to_int_signed`, and `bitacc_replace` implementations remain unchanged. Root-owned dispatch and Native Maude delegations are required for end-to-end execution; they were present for the GREEN runs as `builtin.ml` dispatch and `builtin_native_numbers.ml` delegations.

## Contract and provenance

The four newly registered numeric entries (`sum_int`, `min_int`, `int_to_bits_unsigned`, `int_to_bits_signed`) have **no original local interpreter oracle**. Their values follow the pinned later-upstream `upstream/ints.rs` and `upstream/numerics.rs`, with the user's approved width cap: width 0 returns `[]`, width 2048 is accepted, and width above 2048 is partial. Width remains a nat input. `sum_int([])=0` and `min_int([])=0`; the original local `max_int([])` runtime error is preserved, even though the later upstream differs. The four registered entries are compared with the frozen local observations in `numeric/observations.tsv` (`numeric/provenance.json` identifies the original-source hashes and probe scope).

Structural `int_to_bits_*` reads the low bits from binary magnitudes: positive integers use their magnitude bits; `int_neg m` denotes `~m`, so its two's-complement bits are the complement of the magnitude bits. It uses `bpow_nat` with a nat exponent, avoiding an int/nat exponent mismatch. `bits_to_int_signed` instead passes `int_pos(len(bits))` to `pow_int`, matching that helper's declared int exponent. `bitacc_replace` keeps the original **unmasked XOR** of the shifted replacement and guards `0 <= l <= m` plus `l <= OCaml max_int` before the shift/power expression.

At `l=m=4611686018427387904` (one above the 63-bit OCaml `max_int`), the original registered builtin actually raises uncaught `Z.Overflow` from `Bigint.to_int_exn`: its local `with Failure msg` does not catch this exception. The direct registry test asserts that exact exception. Both rewrite surfaces leave the application partial. The source was not changed to convert the exception into a returned runtime error. The first boundary test correctly failed on this unexpected exception; see `boundary-index-red.log`.

## Test method and results

The test-only `spectec/test/rewrite/builtin-numbers.spectec` adds eight anchor definitions so pruning retains otherwise uncalled numeric heads. These anchors do not define builtin behavior and are not an original-source oracle. The test evaluates ground calls in both the Native emitted Maude module and the Structural Analysis-surface MFE module, and checks direct P4 builtin registry outcomes. It covers empty/nonempty aggregates, signed/unsigned bit interpretation, signed empty partiality, negative and unmasked replacement, reversed/negative/overflowing indices, width 0/2048/2049, and negative integer bit patterns.

The **valid prepatch RED** used the frozen original binary `sweeps/builtin-rules-20261215/prepatch/bin/spectec` to emit `baseline-module.maude` from the frozen 103 P4 specs plus the anchor fixture. `baseline-emit.json` records the exact command and SHA-256: binary `7b449bc47dc1bbcb7af6ebf5ab45559f070c57588cd5ae33788480b4ccfe24d7`, module `e5fa00135bd746cb3bf390b6f2b20293bf698dfdf7282f958d36682a1e1588f9`. With corrected direct `$builtin` start terms, `baseline-red.log` exits 1: 16 expected-success cases remain stuck at their builtin heads. Partial cases remaining stuck are expected. This RED establishes the missing rewrite behavior, **not** original interpreter values for the four missing local entries. Earlier `red.log` (all `$downerr`) is **harness-invalid**: it used `meta_start_app`, which re-sanitized the `$` in builtin names. It must not be cited as semantic RED.

The current test command `opam exec --switch=spectecx -- dune test --force spectec/test/rewrite/test_builtin_numbers.exe` exits 0 (`green.log`): **23 Structural and 23 Native ground reductions** pass, plus direct registry checks. With `SPECTEC_NUMERIC_TEST_CAP=1`, the same command exits 0 (`width-2048.log`): **25 Structural and 25 Native reductions**, including both functions at width 2048. The cap probe took about 23 seconds; it remains optional in the default suite to keep routine test time down. Width 2049 remains a tested partial outcome in the default suite.

The real Analysis exporter intentionally leaves `isStuckHead` uninterpreted for CRC. Its emitted `band-nat` recursive rule therefore cannot be used as a ground execution oracle without completing that predicate: direct probe shows `bdiv(2,2) -> bone` but `isStuckHead(bone)` stuck. The uncompleted module and output are retained as `structural-uncompleted.maude`, `structural-uncompleted-output.txt`, and `structural-guard-probe.txt`. The test adds **only to its in-memory execution copy** head-specific equations, using the emitted operator signatures: defined heads map to `true`, constructors to `false`. It verifies `isStuckHead($max-int(nil)) -> true`, `isStuckHead($sum-int(cons($max-int(nil),nil))) -> true` for a defined call with a nested stuck argument, and `isStuckHead(bone) -> false`. It never adds a blanket `isStuckHead(any)=false` rule, and it leaves the production Analysis module and proof feed unchanged. These equations use narrow MFE argument sorts, so a malformed nested call present only at kind `Val` might remain unclassified; this is conservative (the guard remains stuck), but the test does not establish full kind-level classifier completeness. These tests demonstrate well-sorted ground reductions, not CRC confluence or full Analysis execution.

An existing rewrite suite run, `opam exec --switch=spectecx -- dune test spectec/test/rewrite`, exited 1 in the captured `rewrite-suite.log` because the concurrently owned eBPF test raised `Sys_error "spectec/specs/p4: No such file or directory"` before its cases; the numeric test passed within that run. The opaque owner subsequently patched its path selection. This numeric report does not claim a whole-suite pass.

## Final hashes

| Artifact | SHA-256 |
| --- | --- |
| `spectec/lib/rewrite/translate/builtin_numbers.ml` | `a605eee76fac85df0c1c2af12c739d8b53ee8495797635f425dacba8b18938f6` |
| `spectec/targets/p4/builtins/ints.ml` | `a9139531531f964f4430e38959adac3797fba543b7d728f10cf1ee071d68d088` |
| `spectec/targets/p4/builtins/numerics.ml` | `7fe1acf17cd78398af55de2c3408de86fe5530dd1f5cd1861dc67dd875e2ef2a` |
| `spectec/test/rewrite/test_builtin_numbers.ml` | `0164c7f01eb14ac7b94b2d80c9e97bfd230abf86a8437806d346228c5044873f` |
| `spectec/test/rewrite/builtin-numbers.spectec` | `dc82a8f18f635a9727043b9fe48a2cbd3010d25f0d12bc2743cfad84d9a01976` |
| `implementation/numbers/baseline-red.log` | `0f8aedef226a3d0f449ee38d7e123430f8278decee39eeaf28954c9ca8baea4e` |
| `implementation/numbers/green.log` | `d7619580e1130ed3d81e898bc737861da9734b9c1a6984778261141580ecc9c2` |
| `implementation/numbers/width-2048.log` | `e597d74109b76ebd6a0193e27387ff00b4cfa9640f35ef53e4c064cbbe1bd44f` |
