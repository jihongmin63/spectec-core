# Numeric source-call reanalysis

This batch decides 24 groups covering 27 member definitions. `inventory.json` records a separately checked original `def` start for each member; `inventory.log` and `inventory.exit` record the tmux run (exit 0). The source snapshot and current P4 spec have matching hashes in `source-snapshot-comparison.json`. The source rules cited here are the original `sweeps/remeasure-69145b19/spec-69145b19` files, while primitive semantics come from the original P4 interpreter implementation. `results.json` gives a verdict and proof for each group. No source, interpreter, old audit, or paper file was edited.

## Scope and common joining lemma

The question is confluence of an **original source call on each finite ground input accepted by its declared input types**, including its premise and RHS helper reductions. It is not global generated CTRS confluence. A ground `value`, `integerValue`, `text`, or `bool*` argument is a constructor value before the call, so reduction cannot change its outer constructor or width equality and activate a different root clause. The original `integerLiteral` grammar (`1-p4-surface/1-syntax.spectec:21-24`) admits `D int`, `nat W int`, and `nat S int`; `integerValue` additionally admits `nat '.' nat V int` (`2-static-runtime/2.1.1-value.spectec:14-17`). No nominal payload-range invariant is used. Width zero, negative integers, and out-of-range payloads remain in scope.

For each applicable root clause below, all premises and the RHS form a fixed finite expression tree. Primitive arithmetic, comparisons, text slicing/concatenation, and boolean/list operations have single results when defined. The source's numeric builtins are deterministic functions of their arguments (`spectec/targets/p4/builtins/numerics.ml:6-170`), and text strip builtins are deterministic or return an error (`spectec/targets/p4/builtins/texts.ml:20-46`). A primitive error/host exception is not a second source rewrite value or normal form. It can prevent a premise from succeeding or stop an evaluation; it does not create a second applicable clause. Eager argument evaluation matters for `$ite`: both arms are defined integer expressions whenever any `$ite` here is reached. The selected result is determined by the Boolean first argument (`0-aux/0.0-stdlib.spectec:18-21`).

For arbitrary reduction order within a fixed RHS, take two first steps. Steps in disjoint subexpressions commute because they do not mutate state; if one is inside the other, the nested helper's induction hypothesis joins them. If the outer step erases or projects an argument, reducing that argument before the outer step cannot change the projected result; all such arguments in these clauses are defined when the outer step fires. If a partial primitive remains stuck, reductions of independent siblings still commute to the same residual expression; no other clause can replace the stuck primitive. Failed premises are applicability tests, not applicable rewrite steps. This establishes a common reduct for every local pair on a ground call, rather than merely uniqueness among successful final values. The argument is by induction on the helper call graph and the well-founded recursive measures below.

`bitstr_to_int(w,n)` returns 0 when `w<=0`; for positive finite `w`, each correction by `2^w` decreases the integer's distance to the signed interval, so it terminates with exactly one integer for every raw `n`, however far outside the nominal range (`numerics.ml:51-65`). `int_to_bitstr(w,n)` uses remainder when `n>=2^w`, increments a negative `n` by the positive `2^w`, or returns `n`; the negative case reaches zero or above in finitely many steps, including `w=0` where `2^w=1` (`:69-77`). `pow2` and shifts iterate a finite offset; negative shift offsets use the identity path (`:6-47`). Bitwise operations are one arbitrary-precision operation (`:79-101`). Unsigned bit-list conversion is a finite left fold. Signed conversion is a finite fold plus optional subtraction, except an empty list reports an error (`:151-170`). These cover the builtin obligations that the earlier audit left open for source-call semantics. Machine resource exhaustion on astronomically large finite numbers is an implementation limit, not a distinct source reduct.

Core arithmetic is deterministic and partial: division requires nonzero divisor **and exact quotient**, and modulo requires nonzero divisor (`spectec/lib/lang/xl/num.ml:65-91`). In particular, `D 1 / D 0`, `D 1 / D 2`, and W division whose raw divisor decodes to zero have no alternate value-producing path. The generated rewrite prelude's `div_int` uses quotient rules (`spectec/lib/rewrite/translate/prelude.ml:275-290`); whether that translation preserves the source's exact-division failure is a separate question and is not used to prove any source-call verdict here.

The source `otherwise` is a fallback when preceding clauses fail, not an unconditional overlapping rule; elaboration explicitly recognizes an `otherwise` last premise as a fallback (`spectec/lib/pass/elaborate/elaborate.ml:1993-2008`). This applies to `$nat_of_integerValue` and recursive text stripping. For the two saturating functions, integer `>0` and `<=0` are complementary. For the V write helper, `n_var=0` and `n_var>0` are complementary because `n_var` has sort nat. In all other assigned groups, outer constructors and operator tokens separate source clauses.

The recursive text strip calls shorten the finite text by a nonempty matching affix (`0-aux/0.0-stdlib.spectec:117-132`; `texts.ml:20-46`). The write helpers recurse on strict subvalues or list tails (`2-static-runtime/2.1.2-value-aux.spectec:135-205`), so a lexicographic depth/list-length measure decreases. The other helpers call only lower-level arithmetic/conversion functions or dispatch once, with no recursive cycle. This closes the induction for all 27 member definitions. The earlier audit's global CTRS status remains outside this proof. The conservative `all-group-dependencies.json` graph reports no earlier TRUE group with a lexical path to this batch's numeric/text builtins; it omits implicit operators and is not a proof of full transitive isolation.

## Original IL/SL edge corroboration

The [edge wrapper](edge-cases.spectec) loads all original clauses unchanged and invokes them through added audit relations. [The harness](numeric-harness.ml) is a local copy of the prior audit's original-interpreter harness with only the observed function name made an argument. Both IL and SL use the full source clause set; the logs include declared-input type checks. The run was supervised in tmux, with exact commands in [the runner](run-edge-cases.sh), per-case logs in `edge-logs/`, status in `edge-status.tsv`, and build status in `build-harness.exit`. These finite examples corroborate the branch analysis but are not the universal proof.

| Input | Original IL and SL observation | Implication |
|---|---|---|
| `$bin_satplus(0 S 0,0 S 0)` and `$bin_satminus(0 S 0,0 S 0)` | Both raise the `Xl.Num.bin` assertion at the nat `0-1` premise (`sat_s0-*`, `satminus_s0-*` logs). | Zero-width signed saturation has no successful alternate branch. |
| `$bin_satplus(0 W -2,0 W 7)` | Both return `0 W 0` (`sat_w0-*` logs). | Out-of-range raw W values remain within the declared input scope. |
| `$nat_of_integerValue(D -1)` and `$nat_of_integerValue(0 S -9)` | Both return `None` and `Some(0)` respectively (`nat_negative-*`, `nat_s0-*`). | Negative int binding falls through; zero-width signed decode is zero. |
| `$bin_div(D 1,D 0)` and `$bin_div(D 1,D 2)` | Both raise the same core arithmetic assertion (`div_zero-*`, `div_nonexact-*`); `$bin_div(D 4,D 2)` returns `D 2`. | Zero and nonexact division are partial, with no competing source value. |
| `$write_value_from_bits'(0 S 0,0,eps)` and W counterpart with raw `-5` | S reports builtin error `bits_to_int_signed: empty bit list`; W returns `(0 W 0,eps)` (`write_s0-*`, `write_w0-*`). | The zero-width constructor split and signed-empty error are explicit. |

The first probe attempt failed to parse negative literals written directly after W/S/D constructors; its full logs and statuses are preserved under `edge-logs-attempt1/`, `edge-status-attempt1.tsv`, and `edge-runner-attempt1.log`. The corrected wrapper uses the source expression form `$(-n)`. A separate early ledger render had a malformed exit-marker string but successfully produced output; `run-results.sh` reran it and recorded exit `0`. Neither setup issue contributes to a verdict.

## Per-group branch proofs

### bin-band

**Members:** `$bin_band`. **Verdict:** TRUE.

The W/W and S/S heads are disjoint; unequal widths or other constructors have no clause. The W branch applies one arbitrary-precision AND then encodes at the width; the S branch decodes both raw payloads, applies the same AND, then encodes. Bitwise operations and both conversions have one terminating result for every finite integer and natural width, including width zero and negative/out-of-range payloads. Ground declared-typed inputs are constructor values, so no reduction in an input can change the top-level case. Each applicable source clause has a fixed RHS; its independent nested reductions commute. The helper facts and the ground-context joining argument are proved in evidence.md. A failed premise is not a source rewrite step, and a primitive error has no competing value or second residual branch. This covers arbitrary finite raw payloads and widths.

Source and primitive references: `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:494`; `spectec/targets/p4/builtins/numerics.ml:51`; `spectec/targets/p4/builtins/numerics.ml:69`; `spectec/targets/p4/builtins/numerics.ml:85`.

### bin-bor

**Members:** `$bin_bor`. **Verdict:** TRUE.

The W/W and S/S heads are disjoint; unequal widths or other constructors have no clause. The W branch applies one arbitrary-precision OR then encodes at the width; the S branch decodes both raw payloads, applies the same OR, then encodes. Bitwise operations and both conversions have one terminating result for every finite integer and natural width, including width zero and negative/out-of-range payloads. Ground declared-typed inputs are constructor values, so no reduction in an input can change the top-level case. Each applicable source clause has a fixed RHS; its independent nested reductions commute. The helper facts and the ground-context joining argument are proved in evidence.md. A failed premise is not a source rewrite step, and a primitive error has no competing value or second residual branch. This covers arbitrary finite raw payloads and widths.

Source and primitive references: `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:524`; `spectec/targets/p4/builtins/numerics.ml:51`; `spectec/targets/p4/builtins/numerics.ml:69`; `spectec/targets/p4/builtins/numerics.ml:85`.

### bin-bxor

**Members:** `$bin_bxor`. **Verdict:** TRUE.

The W/W and S/S heads are disjoint; unequal widths or other constructors have no clause. The W branch applies one arbitrary-precision XOR then encodes at the width; the S branch decodes both raw payloads, applies the same XOR, then encodes. Bitwise operations and both conversions have one terminating result for every finite integer and natural width, including width zero and negative/out-of-range payloads. Ground declared-typed inputs are constructor values, so no reduction in an input can change the top-level case. Each applicable source clause has a fixed RHS; its independent nested reductions commute. The helper facts and the ground-context joining argument are proved in evidence.md. A failed premise is not a source rewrite step, and a primitive error has no competing value or second residual branch. This covers arbitrary finite raw payloads and widths.

Source and primitive references: `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:509`; `spectec/targets/p4/builtins/numerics.ml:51`; `spectec/targets/p4/builtins/numerics.ml:69`; `spectec/targets/p4/builtins/numerics.ml:85`.

### bin-concat

**Members:** `$bin_concat`. **Verdict:** TRUE.

The text/text clause and W/W, W/S, S/W, S/S numeric clauses have disjoint constructor heads. Text concatenation has one result. Each numeric branch deterministically shifts the left raw or decoded payload by the right width, adds the right RAW payload and the two widths, then encodes. This is true even when a signed-right payload is negative or outside its nominal range; that changes the value, not the number of paths. Ground declared-typed inputs are constructor values, so no reduction in an input can change the top-level case. Each applicable source clause has a fixed RHS; its independent nested reductions commute. The helper facts and the ground-context joining argument are proved in evidence.md. A failed premise is not a source rewrite step, and a primitive error has no competing value or second residual branch. This covers arbitrary finite raw payloads and widths.

Source and primitive references: `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:539`; `spectec/targets/p4/builtins/numerics.ml:6`; `spectec/targets/p4/builtins/numerics.ml:51`; `spectec/targets/p4/builtins/numerics.ml:69`.

### bin-div

**Members:** `$bin_div`. **Verdict:** TRUE.

Only D/D and equal-width W/W heads exist, and they are disjoint. The W branch decodes both payloads, performs division, then encodes the result. Division additionally requires an exact quotient; a zero divisor or nonexact quotient has no value-producing arithmetic step. At width zero the decoded divisor is zero; an out-of-range raw divisor may also decode to zero. Those cases fail or remain stuck in the sole branch, rather than choosing a second result. S and mismatched-width calls have no rule. Ground declared-typed inputs are constructor values, so no reduction in an input can change the top-level case. Each applicable source clause has a fixed RHS; its independent nested reductions commute. The helper facts and the ground-context joining argument are proved in evidence.md. A failed premise is not a source rewrite step, and a primitive error has no competing value or second residual branch. This covers arbitrary finite raw payloads and widths.

Source and primitive references: `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:218`; `spectec/targets/p4/builtins/numerics.ml:51`; `spectec/targets/p4/builtins/numerics.ml:69`; `spectec/lib/lang/xl/num.ml:65`.

### bin-ge

**Members:** `$bin_ge`. **Verdict:** TRUE.

The D/D, equal-width W/W, and equal-width S/S heads are pairwise disjoint. D and W compare the stored integers with >=; S decodes both payloads first and compares with >=. Comparison and signed decoding are total and single-valued on finite ground values, including width zero and arbitrary raw payloads. Mismatched constructors or widths have no clause. Ground declared-typed inputs are constructor values, so no reduction in an input can change the top-level case. Each applicable source clause has a fixed RHS; its independent nested reductions commute. The helper facts and the ground-context joining argument are proved in evidence.md. A failed premise is not a source rewrite step, and a primitive error has no competing value or second residual branch. This covers arbitrary finite raw payloads and widths.

Source and primitive references: `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:350`; `spectec/targets/p4/builtins/numerics.ml:51`; `spectec/lib/lang/xl/num.ml:94`.

### bin-gt

**Members:** `$bin_gt`. **Verdict:** TRUE.

The D/D, equal-width W/W, and equal-width S/S heads are pairwise disjoint. D and W compare the stored integers with >; S decodes both payloads first and compares with >. Comparison and signed decoding are total and single-valued on finite ground values, including width zero and arbitrary raw payloads. Mismatched constructors or widths have no clause. Ground declared-typed inputs are constructor values, so no reduction in an input can change the top-level case. Each applicable source clause has a fixed RHS; its independent nested reductions commute. The helper facts and the ground-context joining argument are proved in evidence.md. A failed premise is not a source rewrite step, and a primitive error has no competing value or second residual branch. This covers arbitrary finite raw payloads and widths.

Source and primitive references: `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:380`; `spectec/targets/p4/builtins/numerics.ml:51`; `spectec/lib/lang/xl/num.ml:94`.

### bin-le

**Members:** `$bin_le`. **Verdict:** TRUE.

The D/D, equal-width W/W, and equal-width S/S heads are pairwise disjoint. D and W compare the stored integers with <=; S decodes both payloads first and compares with <=. Comparison and signed decoding are total and single-valued on finite ground values, including width zero and arbitrary raw payloads. Mismatched constructors or widths have no clause. Ground declared-typed inputs are constructor values, so no reduction in an input can change the top-level case. Each applicable source clause has a fixed RHS; its independent nested reductions commute. The helper facts and the ground-context joining argument are proved in evidence.md. A failed premise is not a source rewrite step, and a primitive error has no competing value or second residual branch. This covers arbitrary finite raw payloads and widths.

Source and primitive references: `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:335`; `spectec/targets/p4/builtins/numerics.ml:51`; `spectec/lib/lang/xl/num.ml:94`.

### bin-lt

**Members:** `$bin_lt`. **Verdict:** TRUE.

The D/D, equal-width W/W, and equal-width S/S heads are pairwise disjoint. D and W compare the stored integers with <; S decodes both payloads first and compares with <. Comparison and signed decoding are total and single-valued on finite ground values, including width zero and arbitrary raw payloads. Mismatched constructors or widths have no clause. Ground declared-typed inputs are constructor values, so no reduction in an input can change the top-level case. Each applicable source clause has a fixed RHS; its independent nested reductions commute. The helper facts and the ground-context joining argument are proved in evidence.md. A failed premise is not a source rewrite step, and a primitive error has no competing value or second residual branch. This covers arbitrary finite raw payloads and widths.

Source and primitive references: `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:365`; `spectec/targets/p4/builtins/numerics.ml:51`; `spectec/lib/lang/xl/num.ml:94`.

### bin-minus

**Members:** `$bin_minus`. **Verdict:** TRUE.

The D/D, equal-width W/W, and equal-width S/S heads are pairwise disjoint. The D branch performs one exact subtraction; each fixed-width branch decodes both payloads, performs that subtraction, and encodes once. Core arithmetic is single-valued and the conversions terminate for every finite width and arbitrary raw integer, including width zero and negative/out-of-range payloads. Constructor or width mismatch leaves the original call stuck without an alternate branch. Ground declared-typed inputs are constructor values, so no reduction in an input can change the top-level case. Each applicable source clause has a fixed RHS; its independent nested reductions commute. The helper facts and the ground-context joining argument are proved in evidence.md. A failed premise is not a source rewrite step, and a primitive error has no competing value or second residual branch. This covers arbitrary finite raw payloads and widths.

Source and primitive references: `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:152`; `spectec/targets/p4/builtins/numerics.ml:51`; `spectec/targets/p4/builtins/numerics.ml:69`; `spectec/lib/lang/xl/num.ml:65`.

### bin-mod

**Members:** `$bin_mod`. **Verdict:** TRUE.

Only D/D and equal-width W/W heads exist, and they are disjoint. The W branch decodes both payloads, performs modulo, then encodes the result. A zero divisor has no value-producing modulo step. At width zero the decoded divisor is zero; an out-of-range raw divisor may also decode to zero. Those cases fail or remain stuck in the sole branch, rather than choosing a second result. S and mismatched-width calls have no rule. Ground declared-typed inputs are constructor values, so no reduction in an input can change the top-level case. Each applicable source clause has a fixed RHS; its independent nested reductions commute. The helper facts and the ground-context joining argument are proved in evidence.md. A failed premise is not a source rewrite step, and a primitive error has no competing value or second residual branch. This covers arbitrary finite raw payloads and widths.

Source and primitive references: `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:232`; `spectec/targets/p4/builtins/numerics.ml:51`; `spectec/targets/p4/builtins/numerics.ml:69`; `spectec/lib/lang/xl/num.ml:65`.

### bin-mul

**Members:** `$bin_mul`. **Verdict:** TRUE.

The D/D, equal-width W/W, and equal-width S/S heads are pairwise disjoint. The D branch performs one exact multiplication; each fixed-width branch decodes both payloads, performs that multiplication, and encodes once. Core arithmetic is single-valued and the conversions terminate for every finite width and arbitrary raw integer, including width zero and negative/out-of-range payloads. Constructor or width mismatch leaves the original call stuck without an alternate branch. Ground declared-typed inputs are constructor values, so no reduction in an input can change the top-level case. Each applicable source clause has a fixed RHS; its independent nested reductions commute. The helper facts and the ground-context joining argument are proved in evidence.md. A failed premise is not a source rewrite step, and a primitive error has no competing value or second residual branch. This covers arbitrary finite raw payloads and widths.

Source and primitive references: `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:200`; `spectec/targets/p4/builtins/numerics.ml:51`; `spectec/targets/p4/builtins/numerics.ml:69`; `spectec/lib/lang/xl/num.ml:65`.

### bin-plus

**Members:** `$bin_plus`. **Verdict:** TRUE.

The D/D, equal-width W/W, and equal-width S/S heads are pairwise disjoint. The D branch performs one exact addition; each fixed-width branch decodes both payloads, performs that addition, and encodes once. Core arithmetic is single-valued and the conversions terminate for every finite width and arbitrary raw integer, including width zero and negative/out-of-range payloads. Constructor or width mismatch leaves the original call stuck without an alternate branch. Ground declared-typed inputs are constructor values, so no reduction in an input can change the top-level case. Each applicable source clause has a fixed RHS; its independent nested reductions commute. The helper facts and the ground-context joining argument are proved in evidence.md. A failed premise is not a source rewrite step, and a primitive error has no competing value or second residual branch. This covers arbitrary finite raw payloads and widths.

Source and primitive references: `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:103`; `spectec/targets/p4/builtins/numerics.ml:51`; `spectec/targets/p4/builtins/numerics.ml:69`; `spectec/lib/lang/xl/num.ml:65`.

### bin-satminus

**Members:** `$bin_satminus`. **Verdict:** TRUE.

The W rule is separate from the S rules. For S, the decoded difference is either strictly positive or nonpositive, never both; the two guards exhaust every successfully computed integer result. Within either selected branch the bound, clamp ($ite on complementary booleans), and encoding are deterministic. For w=0, the signed computation of w-1 raises the core nat-subtraction assertion in both original IL and SL probes; it cannot activate the other guard. W raw payloads may be negative/out of range but still follow the sole deterministic clamp expression. Ground declared-typed inputs are constructor values, so no reduction in an input can change the top-level case. Each applicable source clause has a fixed RHS; its independent nested reductions commute. The helper facts and the ground-context joining argument are proved in evidence.md. A failed premise is not a source rewrite step, and a primitive error has no competing value or second residual branch. This covers arbitrary finite raw payloads and widths.

Source and primitive references: `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:170`; `spectec/targets/p4/builtins/numerics.ml:41`; `spectec/targets/p4/builtins/numerics.ml:51`; `spectec/targets/p4/builtins/numerics.ml:69`; `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:18`; `spectec/lib/lang/xl/num.ml:72`.

### bin-satplus

**Members:** `$bin_satplus`. **Verdict:** TRUE.

The W rule is separate from the S rules. For S, the decoded sum is either strictly positive or nonpositive, never both; the two guards exhaust every successfully computed integer result. Within either selected branch the bound, clamp ($ite on complementary booleans), and encoding are deterministic. For w=0, the signed computation of w-1 raises the core nat-subtraction assertion in both original IL and SL probes; it cannot activate the other guard. W raw payloads may be negative/out of range but still follow the sole deterministic clamp expression. Ground declared-typed inputs are constructor values, so no reduction in an input can change the top-level case. Each applicable source clause has a fixed RHS; its independent nested reductions commute. The helper facts and the ground-context joining argument are proved in evidence.md. A failed premise is not a source rewrite step, and a primitive error has no competing value or second residual branch. This covers arbitrary finite raw payloads and widths.

Source and primitive references: `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:121`; `spectec/targets/p4/builtins/numerics.ml:41`; `spectec/targets/p4/builtins/numerics.ml:51`; `spectec/targets/p4/builtins/numerics.ml:69`; `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:18`; `spectec/lib/lang/xl/num.ml:72`.

### int-of-integervalue

**Members:** `$int_of_integerValue`. **Verdict:** TRUE.

D, W, S, and V are four distinct integerValue constructors. D/W/V project the stored integer exactly once; S invokes bitstr_to_int once. That conversion returns zero for width zero and otherwise corrects by +/-2^w into the signed interval; each correction strictly decreases distance to this finite interval, so it terminates even for very negative or out-of-range raw payloads. No two clauses can fire on the same input. Ground declared-typed inputs are constructor values, so no reduction in an input can change the top-level case. Each applicable source clause has a fixed RHS; its independent nested reductions commute. The helper facts and the ground-context joining argument are proved in evidence.md. A failed premise is not a source rewrite step, and a primitive error has no competing value or second residual branch. This covers arbitrary finite raw payloads and widths.

Source and primitive references: `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.1.2-value-aux.spectec:36`; `spectec/targets/p4/builtins/numerics.ml:51`; `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:21`.

### nat-of-integervalue

**Members:** `$nat_of_integerValue`. **Verdict:** TRUE.

The only non-fallback clause calls the single-valued int_of_integerValue and binds its result as a nat. If that binding succeeds it yields that unique nat; if it fails (in particular for a negative D/W/V payload or negative signed decode), the otherwise clause alone yields eps. The fallback is not simultaneously applicable with a successful first clause. Width zero S decodes to zero, not an ambiguous value. Ground declared-typed inputs are constructor values, so no reduction in an input can change the top-level case. Each applicable source clause has a fixed RHS; its independent nested reductions commute. The helper facts and the ground-context joining argument are proved in evidence.md. A failed premise is not a source rewrite step, and a primitive error has no competing value or second residual branch. This covers arbitrary finite raw payloads and widths.

Source and primitive references: `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.1.2-value-aux.spectec:44`; `spectec/targets/p4/builtins/numerics.ml:51`; `spectec/lib/pass/elaborate/elaborate.ml:1995`.

### strip-prefix-rec

**Members:** `$strip_prefix_rec`. **Verdict:** TRUE.

The recursive clause requires a nonempty prefix and a true corresponding starts_with test. The text builtin then removes exactly that matching prefix, strictly decreasing the finite text length. Induction on text length gives a unique recursive result; the otherwise clause applies exactly when the recursive clause cannot apply, including an empty affix. If the builtin reports a nonmatch/error, the recursive clause has no successful premises and the fallback is the sole source result. Ground declared-typed inputs are constructor values, so no reduction in an input can change the top-level case. Each applicable source clause has a fixed RHS; its independent nested reductions commute. The helper facts and the ground-context joining argument are proved in evidence.md. A failed premise is not a source rewrite step, and a primitive error has no competing value or second residual branch. This covers arbitrary finite raw payloads and widths.

Source and primitive references: `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:117`; `spectec/targets/p4/builtins/texts.ml:20`; `spectec/lib/pass/elaborate/elaborate.ml:1995`.

### strip-suffix-rec

**Members:** `$strip_suffix_rec`. **Verdict:** TRUE.

The recursive clause requires a nonempty suffix and a true corresponding ends_with test. The text builtin then removes exactly that matching suffix, strictly decreasing the finite text length. Induction on text length gives a unique recursive result; the otherwise clause applies exactly when the recursive clause cannot apply, including an empty affix. If the builtin reports a nonmatch/error, the recursive clause has no successful premises and the fallback is the sole source result. Ground declared-typed inputs are constructor values, so no reduction in an input can change the top-level case. Each applicable source clause has a fixed RHS; its independent nested reductions commute. The helper facts and the ground-context joining argument are proved in evidence.md. A failed premise is not a source rewrite step, and a primitive error has no competing value or second residual branch. This covers arbitrary finite raw payloads and widths.

Source and primitive references: `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:127`; `spectec/targets/p4/builtins/texts.ml:33`; `spectec/lib/pass/elaborate/elaborate.ml:1995`.

### un-bnot

**Members:** `$un_bnot`. **Verdict:** TRUE.

The W and S heads are disjoint and have the same fixed calculation: bneg(i), compare with zero, and either keep it or add pow2(w). bneg and pow2 are total deterministic primitives for every finite raw integer and natural width. At width zero an arbitrary raw payload may yield a negative or out-of-range result because this clause does not re-encode it; that still has a unique source reduction. Ground declared-typed inputs are constructor values, so no reduction in an input can change the top-level case. Each applicable source clause has a fixed RHS; its independent nested reductions commute. The helper facts and the ground-context joining argument are proved in evidence.md. A failed premise is not a source rewrite step, and a primitive error has no competing value or second residual branch. This covers arbitrary finite raw payloads and widths.

Source and primitive references: `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:43`; `spectec/targets/p4/builtins/numerics.ml:41`; `spectec/targets/p4/builtins/numerics.ml:79`; `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:18`.

### un-minus

**Members:** `$un_minus`. **Verdict:** TRUE.

The D, W, and S heads are disjoint. D negates once; W computes pow2(w)-i and encodes; S first decodes -i and then encodes. All these operations have one result for arbitrary finite raw integers, including negative/out-of-range i and width zero; any absent constructor rule stays stuck. Independent nested arithmetic reductions commute. Ground declared-typed inputs are constructor values, so no reduction in an input can change the top-level case. Each applicable source clause has a fixed RHS; its independent nested reductions commute. The helper facts and the ground-context joining argument are proved in evidence.md. A failed premise is not a source rewrite step, and a primitive error has no competing value or second residual branch. This covers arbitrary finite raw payloads and widths.

Source and primitive references: `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:81`; `spectec/targets/p4/builtins/numerics.ml:41`; `spectec/targets/p4/builtins/numerics.ml:51`; `spectec/targets/p4/builtins/numerics.ml:69`; `spectec/lib/lang/xl/num.ml:57`.

### un-op

**Members:** `$un_op`. **Verdict:** TRUE.

The four source operator tokens ~, !, +, - are pairwise distinct and each dispatches once to un_bnot, un_lnot, un_plus, or un_minus respectively. The latter helpers have disjoint constructor clauses; logical not is Boolean negation, plus returns the numeric input, and the two other helpers are proved here. Any input outside those helper heads is stuck on its sole dispatch path. Ground declared-typed inputs are constructor values, so no reduction in an input can change the top-level case. Each applicable source clause has a fixed RHS; its independent nested reductions commute. The helper facts and the ground-context joining argument are proved in evidence.md. A failed premise is not a source rewrite step, and a primitive error has no competing value or second residual branch. This covers arbitrary finite raw payloads and widths.

Source and primitive references: `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:51`; `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:59`; `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:69`; `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:81`.

### write-value-field-from-bits-prime

**Members:** `$write_value_field_from_bits_prime, $write_value_fields_from_bits_prime, $write_value_from_bits_prime, $write_values_from_bits_prime`. **Verdict:** TRUE.

For every finite ground value tree, recurse by a lexicographic measure of tree depth and list length. The bool, W, S, V, STRUCT, HEADER, enum, ARRAY, and HEADER_STACK heads of write_value_from_bits' are disjoint; V with n_var=0 and V with n_var>0 are complementary. All guarded slices have deterministic indices and disjoint consumed/residual parts. The W zero-width case encodes unsigned empty bits as zero; the S zero-width case reaches the signed-empty primitive error, with no alternative clause. n_var may exceed n_max, and raw payloads may be arbitrary; neither creates an overlap. The list helpers split eps/cons; the field helper has one field pattern and delegates to the strictly smaller contained value. Each recursive call returns a unique value/residual pair or fails, and residual bits are threaded without branching. A shortage of bits fails the only matching clause. Ground declared-typed inputs are constructor values, so no reduction in an input can change the top-level case. Each applicable source clause has a fixed RHS; its independent nested reductions commute. The helper facts and the ground-context joining argument are proved in evidence.md. A failed premise is not a source rewrite step, and a primitive error has no competing value or second residual branch. This covers arbitrary finite raw payloads and widths.

Source and primitive references: `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.1.2-value-aux.spectec:175`; `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.1.2-value-aux.spectec:166`; `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.1.2-value-aux.spectec:135`; `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.1.2-value-aux.spectec:157`; `spectec/targets/p4/builtins/numerics.ml:151`; `spectec/targets/p4/builtins/numerics.ml:164`.

### write-value-from-bits

**Members:** `$write_value_from_bits`. **Verdict:** TRUE.

The wrapper has one clause. By the structural induction for the four primed helpers, its helper call yields at most one updated-value/residual pair; the wrapper accepts it exactly when the residual is eps. An excess suffix prevents that sole clause from applying, and a signed zero-width or short-bit-list error likewise cannot select another clause. Ground declared-typed inputs are constructor values, so no reduction in an input can change the top-level case. Each applicable source clause has a fixed RHS; its independent nested reductions commute. The helper facts and the ground-context joining argument are proved in evidence.md. A failed premise is not a source rewrite step, and a primitive error has no competing value or second residual branch. This covers arbitrary finite raw payloads and widths.

Source and primitive references: `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.1.2-value-aux.spectec:131`; `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.1.2-value-aux.spectec:135`; `spectec/targets/p4/builtins/numerics.ml:164`.

