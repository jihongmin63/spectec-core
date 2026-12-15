# Independent review of numeric batch by maps

I inspected all 24 representative groups (27 member definitions) against the original `sweeps/remeasure-69145b19/spec-69145b19` clauses, the original numeric/text interpreter builtins, and the candidate `batches/numeric/results.json` and `evidence.md`. Scope is original source-call confluence on finite ground values of the declared sorts, including premise and RHS reductions. Generated CTRS preservation is a separate matter.

The candidate correctly retains raw natural widths including zero, arbitrary signed payloads, negative and out-of-range integers, empty bit lists, and failed primitive calls. The source arithmetic uses disjoint D/W/S/V constructors and equal-width patterns; saturating signed clauses use complementary `>0` and `<=0` guards. `bitstr_to_int` handles width zero and otherwise moves a raw integer toward a finite signed interval; `int_to_bitstr` terminates by a positive modulus for natural widths. Exact-quotient division and nonzero modulo are partial but single-valued. The bit-write helpers descend structurally through values and lists; V zero and positive-width clauses are disjoint, while signed zero-width decoding reports one error. `otherwise` in text stripping and nat projection is fallback semantics. Those observations support the candidate's helper normalization and stuck-branch arguments; no same-input divergent normal forms were found.

The source `b*[w:n_t]` uses a start index and length (`spectec/lib/interp/runtime/expression.ml:337-367`), consistent with the candidate's consumed-prefix/residual-suffix account when `n_t=|b*|-w`. `numerics.ml:151-170` verifies the signed empty-list error. I independently checked the source definition inventory and found the listed 27 members. Each acceptance below is for source confluence only; it does not certify translated arithmetic behavior.

| Group | Disposition | Independent branch and dependency check |
| --- | --- | --- |
| <a id="bin-band"></a>`$bin_band` | accepted | W and S heads disjoint; fixed AND and terminating conversions (`3-operations.spectec:494-507`). |
| <a id="bin-bor"></a>`$bin_bor` | accepted | W and S heads disjoint; fixed OR and terminating conversions (`:524-537`). |
| <a id="bin-bxor"></a>`$bin_bxor` | accepted | W and S heads disjoint; fixed XOR and terminating conversions (`:509-522`). |
| <a id="bin-concat"></a>`$bin_concat` | accepted | Text and four W/S pair heads are disjoint; each shift, sum, width and encoding is fixed even for raw negative payloads (`:539-570`). |
| <a id="bin-div"></a>`$bin_div` | accepted | D/D and equal-width W/W separate; zero and nonexact divisor cases yield no alternate source value (`:218-230`; `spectec/lib/lang/xl/num.ml:65-91`). |
| <a id="bin-ge"></a>`$bin_ge` | accepted | D, W and S heads separate; signed decoding and comparison are single-valued (`:350-362`). |
| <a id="bin-gt"></a>`$bin_gt` | accepted | Same partition and unique strict greater-than result (`:380-392`). |
| <a id="bin-le"></a>`$bin_le` | accepted | Same partition and unique non-strict less-than result (`:335-347`). |
| <a id="bin-lt"></a>`$bin_lt` | accepted | Same partition and unique strict less-than result (`:365-377`). |
| <a id="bin-minus"></a>`$bin_minus` | accepted | D/W/S heads disjoint; fixed subtraction and conversions (`:152-168`). |
| <a id="bin-mod"></a>`$bin_mod` | accepted | D/D and W/W separate; zero divisor is partial, not a competing rule (`:232-244`; `num.ml:65-91`). |
| <a id="bin-mul"></a>`$bin_mul` | accepted | D/W/S heads disjoint; fixed multiplication and conversions (`:200-216`). |
| <a id="bin-plus"></a>`$bin_plus` | accepted | D/W/S heads disjoint; fixed addition and conversions (`:103-119`). |
| <a id="bin-satminus"></a>`$bin_satminus` | accepted | W single clause; S sign guards complement each other, and width-zero underflow cannot open another branch (`:170-198`). |
| <a id="bin-satplus"></a>`$bin_satplus` | accepted | W single clause; S sign guards complement each other, with the same width-zero treatment (`:121-150`). |
| <a id="int-of-integerValue"></a>`$int_of_integerValue` | accepted | D/W/S/V heads disjoint; S conversion terminates for all natural widths and raw integers (`2.1.2-value-aux.spectec:36-42`). |
| <a id="nat-of-integerValue"></a>`$nat_of_integerValue` | accepted | Unique integer conversion either binds a natural or fails, after which `otherwise` alone yields absent (`:44-48`). |
| <a id="strip-prefix-rec"></a>`$strip_prefix_rec` | accepted | Nonempty matched prefix strictly shortens text; `otherwise` is exclusive (`0.0-stdlib.spectec:117-125`). |
| <a id="strip-suffix-rec"></a>`$strip_suffix_rec` | accepted | Nonempty matched suffix strictly shortens text; `otherwise` is exclusive (`:127-135`). |
| <a id="un-bnot"></a>`$un_bnot` | accepted | W/S heads disjoint; fixed bneg, comparison and `ite` (`3-operations.spectec:43-49`). |
| <a id="un-minus"></a>`$un_minus` | accepted | D/W/S heads disjoint; fixed negation or bit conversions, including width zero (`:81-90`). |
| <a id="un-op"></a>`$un_op` | accepted | Four operator tokens dispatch once; helper heads remain disjoint (`:51-92`). |
| <a id="write-value-field-from-bits-prime"></a>`$write_value_field_from_bits_prime` and three grouped helpers | accepted | Field recursion and list-tail recursion decrease a structural measure; V `0`/`>0` guards disjoint; signed empty bits error is unique (`2.1.2-value-aux.spectec:135-205`). |
| <a id="write-value-from-bits"></a>`$write_value_from_bits` | accepted | Sole wrapper accepts the unique primed result only with empty residual (`:131-133`). |

No changes requested. The accepted proofs require their stated original interpreter semantics, especially exact division, signed empty-bit error, and source fallback; they do not depend on CRC results.
