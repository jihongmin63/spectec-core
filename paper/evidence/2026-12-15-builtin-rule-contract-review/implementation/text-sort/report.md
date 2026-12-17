# Task 2: text and stable sort implementation

Implemented `$text_to_int`, `$split_text`, and `$sort_` in `builtin_text_sort.ml`, with interpreter registrations for the previously missing split and sort functions. The local registered `text_to_int` interpreter remains unchanged. The root-owned dispatcher and Maude delegation wiring were connected during integration; this module supplies the Native delegation equations.

## Contract decisions

- `$sort_` sorts natural keys in ascending order and keeps distinct payloads with equal keys in their input order. The structural insertion rules insert a head before equal-key elements of its already sorted tail. The interpreter uses `List.stable_sort` and returns the original pair values.
- `$split_text` requires a separator of exactly one byte and retains leading, adjacent, trailing, and whole-input empty fields. Invalid separators remain partial in both rewrite modes; the interpreter returns a runtime error. The returned list is tagged `text*`, correcting the upstream `bool*` construction in accordance with the user's approved decision and the local declaration.
- `$text_to_int` follows local OCaml 5.1.1 `int_of_string` on a 63-bit machine: signs, decimal and radix prefixes (`0x`, `0o`, `0b`, `0u`, with uppercase variants), underscores after a first digit, decimal bounds, nondecimal unsigned reinterpretation, and partial failures for invalid or overflowing text. Native equations are distinct from the structural character-list parser. The earlier decimal-only Native delegation was removed by the root owner.

## Verification

The preimplementation RED run is in `RED.log`: a valid Native call to `$hex_test` reached `$text_to_int(txt("0xFF"))` and stayed stuck, rather than yielding `int(255)`. Its debug lines record the valid quoted Maude start term; an earlier invalid-start harness attempt was discarded.

Final command (status 0):

```sh
opam exec --switch=spectecx -- dune exec spectec/test/rewrite/test_builtin_text_sort.exe
```

`GREEN.log` records the passing run. The test executes 22 Native Maude reductions and 20 Structural ground-rule reductions. Cases include stable equal-key ties, sorted/reversed/empty/singleton lists, empty split fields and invalid byte separators, decimal and prefixed integer boundaries, unsigned wrap, underscores, and partial parse errors. Structural tests reduce the generated `Rewrite.Analysis` rule system with a ground conditional-term reducer in the test; the Native cases use the generated Maude module and the actual Maude runner. `git diff --check` passed for the tracked interpreter edits.

`OCAML-ORACLE.log` records direct OCaml 5.1.1 probes for `0u`/`0U`, negative unsigned and hexadecimal wrap boundaries, and invalid/overflow exceptions. These supplement the previously frozen 31 local runtime observations in `numeric/observations.tsv`; the split and sort expectations instead come from the pinned later-upstream sources, with the approved split result-type correction.

Owned source SHA-256:

```text
3d073fb4ef7a0679ed70f58b821d8eb23f827dd5baa19c88cc0933ca5d3758ee  spectec/lib/rewrite/translate/builtin_text_sort.ml
6bc89d199a8a33dd9e8d4a9c6261df91cfc59c2a8d66f4d81381a1c21c243a0d  spectec/targets/p4/builtins/texts.ml
fd011306850e0caade06b4eaeeead84dec7b1a4e90acb433b2bb41673c08bd60  spectec/targets/p4/builtins/lists.ml
7e3183dab5ae74958d7878e8fecd660b3d421e7229788ff529fb67580f80c168  spectec/test/rewrite/test_builtin_text_sort.ml
```
