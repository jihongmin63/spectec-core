# Independent text/sort review

Reviewer: root, separate from implementation author implement_text_sort.

The stable insertion rule processes the tail first and places the earlier head
before equal keys (`<=`), preserving the pinned upstream stable ordering. The
companion uses `List.stable_sort` and returns the original tuple payloads.
Split preserves empty fields and accepts exactly one byte; its registered return
type is checked explicitly as `text*`, including the user-approved correction of
the upstream metadata error.

Review found and resolved missing parser coverage for radix/sign/underscore
branches and missing direct companion checks. The original implementation had
already corrected `0u`/`0U` and negative minimum-integer wrap after root review.
The final independent corpus contains 42 strings, each checked against the
unchanged OCaml 5.1.1 `int_of_string` contract in both the generated Native module
and the Structural ground reducer. It includes all radix branches, signs,
underscore positions, missing digits, whitespace, invalid digits, overflow,
unsigned wrap and negative minimum. This is an original local oracle only for
text_to_int; split/sort expectations remain contract-derived for the previously
unregistered functions.

The test previously worked from repository-root `dune exec` but did not resolve
Maude from the `dune test` working directory. A path fallback now supports both.
Direct registered split/sort invocations check result values, stable ties,
invalid separators and the result type. No original interpreter contract was
changed by these test additions.

Verification: `opam exec --switch=spectecx -- dune test spectec/test/rewrite/test_builtin_text_sort.exe`
exited 0 with normal warning settings. Log:
`text-sort/independent-validation.log` (42 original checks, 42 paired parser
cases, 5 companion checks). The lightweight Structural reducer checks concrete
ground reductions; it is not a confluence or termination proof.

No remaining implementation defect found in this review. Exhaustive testing of
unbounded strings or polymorphic payloads is not claimed.
