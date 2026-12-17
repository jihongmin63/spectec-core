# Builtin rule completion and remeasurement

Base commit: `d36f570ff94994dcf600cc75b7027e08d6823e3f`, branch `new-rewrite-paper`.
The fifteen analysis builtin implementations and six missing interpreter registrations are implemented and have passed the final integration run. Measurement and publication are complete; the linked dataset and generated manuscript record the new totals.

## Contracts and implementations

| Builtins | Contract and implementation evidence |
| --- | --- |
| sum_int, max_int, min_int, bits_to_int_unsigned, bits_to_int_signed, int_to_bits_unsigned, int_to_bits_signed, bitacc_replace | [Numeric implementation report](implementation/numbers/report.md), [independent review](implementation/review-numbers.md), fixed-local observations in numeric/ |
| text_to_int, split_text, sort_ | [Text/sort independent review](implementation/review-text-sort.md), implementation/text-sort/, sort/ and pinned upstream/ |
| init_objectState, init_archState, eval_extern_function_call, eval_extern_method_call | [Opaque implementation report](implementation/opaque/report.md), [independent review](implementation/numbers/opaque-cross-review.md), opaque/ |

The registered builtins follow the fixed local interpreter. The six previously unregistered builtins have no original local execution oracle: sum_int, min_int, split_text, sort_, int_to_bits_unsigned and int_to_bits_signed use the separately recorded upstream contracts and companion implementations. The user explicitly adopted the upstream bit-width limit of 2,048, including over-limit errors and empty output at width zero, and approved correcting split_text's erroneous bool* result annotation to the declared text*. Stable sort preserves original order among equal natural keys. Extern callback state threading and partial-error behavior follow the local eBPF implementation; the report distinguishes Analysis rules, Native execution, and the remaining opaque output-decoder limitation.

The generic struct-alias field/update forwarders needed by opaque callback dependencies are documented in [alias-accessor.md](alias-accessor.md). Their effects are included in the global input comparison rather than presumed to fall within the original 47 candidates.

## Verification

[integration/verification.json](integration/verification.json) records the final passing build, full rewrite suite, paper tests, diff check, inventory, source hashes and binary hash. The inventory covers all 50 declarations and checks actual Analysis heads for the fifteen added builtins using explicit test-only reachability anchors. Those anchors do not enter measurement inputs.

Invalid early harness observations and integration failures are retained and identified in the component reports and progress ledger. Finite execution agreement is evidence for the tested cases, not a termination or confluence proof.

## Measurement boundary and provenance

The measured population remains 868 definitions. Unsupported extern-evaluation dependencies remain excluded. Completing callback rules does not reintroduce those definitions. The original source-call audit of 398 definitions / 394 groups and its TRUE 395, FALSE 1, UNKNOWN 2 outcomes are historical and separate from the full checker population. Its FALSE remains attributed to KunJeong issue 480.

The frozen prepatch exporter reproduced all 868 published CRC input hashes and all 868 published termination TRS hashes, with 766 CRC groups. See `sweeps/builtin-rules-20261215/prepatch/published-feed-comparison.json`. The postpatch export compares every measured definition and preserves per-checker encoded input hashes, source aliases, dependencies and CRC group membership. Old results can be reused only where those inputs remain compatible.

New runs, logs and frozen inputs reside exclusively under `sweeps/builtin-rules-20261215/`. The new merged dataset will be `paper/data/evaluation-2026-12-15-builtin-rules/`. Previous evidence, datasets and frozen runs are not overwritten. The inherited solver, wall-clock, scheduling, memory and retry settings are recorded in the new run manifests. TIMEOUT and resource failures remain inconclusive; CRC YES alone does not establish source-language confluence.

The completed export identifies **72 changed definitions: 29 functions and 43 relations**. All original 47 candidates change. The additional 25 are 21 struct-alias dependents and four opaque-state subtype/equality dependents. Both CTRS and termination TRS inputs change for all 72. The population stays at 868 and its partition stays at 766 CRC groups, with no splits or merges. The queue contains **432 termination jobs and 40 CRC representative jobs**; the other 796 definitions reuse unchanged inputs. Exact memberships and the four opaque-only input differences are recorded through `postpatch/affected-definitions.tsv` and `postpatch/validation-approved.json`.

The termination supervisor started at **2026-12-15T06:55:50Z** in tmux `builtin-measurements-20261215`, with six active checker jobs. CRC follows sequentially under the same six-slot resource allocation. `measurement-driver.json` and each run's `progress.json` record live state. The publication watcher merges only after both queues finish and its prepared script/source hashes still match; any failure is retained in `publication-progress.json`. The revised PDF target is `paper/build-builtin-rules-20261215/main.pdf`, leaving the old `paper/build/main.pdf` intact.

Known min_nat, strip_prefix and strip_suffix semantic mismatches are outside this patch and remain unresolved. No external Claude transfer is performed.

## Completed measurement publication

Both frozen measurement queues completed. Their results were merged into `paper/data/evaluation-2026-12-15-builtin-rules/`; the revised PDF is `paper/build-builtin-rules-20261215/main.pdf`. See [publication/result.json](publication/result.json) for exact commands, exit codes, output hashes and preservation checks. Checker failures and inconclusive outcomes remain in the dataset.
