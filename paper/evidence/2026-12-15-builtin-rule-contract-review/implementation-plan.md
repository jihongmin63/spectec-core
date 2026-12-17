# Fifteen builtin analysis rules and affected measurement implementation plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development or superpowers:executing-plans to implement this plan task-by-task. Track checked steps and evidence in progress.md.

**Goal:** Supply all fifteen missing analysis builtin rules, verify their contracts, regenerate the complete measured population, rerun changed termination feeds and CRC groups, and publish consistent new data and paper artifacts.

**Architecture:** Extend the existing structural/native scalar seam with three separately owned builtin rule modules, dispatched by the current builtin rule generator. Preserve the frozen local interpreter semantics for registered builtins; supply missing native implementations from pinned later upstream contracts with the user's explicit decisions below. Reuse old measurement results only for unchanged inputs with compatible settings, retaining a new immutable result tree.

**Tech stack:** OCaml 5.1.1 / opam switch spectecx, dune, Maude structural/native execution, six termination tools, MFE CRC, Python reporting, LaTeX.

**Spec:** The user's original task, recorded contract findings in sort/findings.md and opaque/evidence.md, numeric/observations.tsv, and measurement/provenance-and-rerun-plan.md.

## Global constraints

- Work in /root/spectec-core on new-rewrite-paper starting at d36f570ff94994dcf600cc75b7027e08d6823e3f. User explicitly selected this checkout/branch; no new worktree.
- Preserve previous evidence A/B, measurement M, frozen sweep snapshots, previous PDFs, and sixteen original untracked harness artifacts. All new execution logs go to new paths.
- Keep the existing finite ground declared-type input population, exact state/equality conventions, and exclusions. Error inputs stay included as partial outcomes; time/resource exhaustion is never FALSE.
- Source-call audit 398/394 is separate from full termination 868 and CRC 868/766 baseline. Do not upgrade source confluence from CRC or individual executions.
- Registered builtins use fixed local source. Missing six have no original local oracle; label later-upstream contract tests separately. Pinned upstream fa21dcc168052c487946bf5ad54d52346041d4f6 is stored under upstream/ with hashes.
- User approved both int_to_bits functions' upstream width cap 2048 (zero width returns empty; above cap errors), keeping all nat inputs in scope. User approved correcting split_text's erroneous upstream bool* result tag to the declared text*, preserving one-byte separator and empty fields.
- Stable ascending sort on natural keys; equal keys preserve original input order. sum_int([])=0 and min_int([])=0 from later upstream; existing max_int([]) remains a local runtime error.
- Do not fix min_nat/strip_prefix/strip_suffix in this work. Record their known mismatches separately. Preserve KunJeong issue 480 attribution; no Claude upload.
- Configured subagents gpt-6-sol/high; controller model/effort not independently exposed or switchable. No backend-attestation claim.
- Independent implementation owners never edit each other's files. Root owns builtin.ml integration, test dune stanzas, final measurement/reporting. No subagents of implementers.

## Review focus

1. Stable equal-key ordering, including distinct payloads, already sorted/reversed input, empty and singleton lists.
2. Machine parsing vs arbitrary integer semantics: local text_to_int uses OCaml 63-bit int_of_string including radix prefixes, underscores, overflow errors, and unsigned reinterpretation.
3. Numeric boundaries: signed empty bits error, negative/unmasked bitacc replacement and invalid indices, widths 0/2048/2049, negative and overflowing integer payloads.
4. Opaque payload equality and externally injected nonempty packets, callback order and ARCH/context updates, machine-int counter behavior; partial failures must not become successful values.
5. Global feed comparison, apostrophe aliases, group split/merge/repr changes, compatible reused provenance, and resource status preservation.

## Task 1: Numeric rules and companion implementations

Files owned: create spectec/lib/rewrite/translate/builtin_numbers.ml; modify spectec/targets/p4/builtins/ints.ml and numerics.ml; create spectec/test/rewrite/test_builtin_numbers.ml and numeric implementation evidence in this directory.
Interface: `rules ~scalars ~orig ~sym name : Rewrite_system.rule list option` (None for nonowned names). Own sum_int, max_int, min_int, bits_to_int_unsigned, bits_to_int_signed, int_to_bits_unsigned, int_to_bits_signed, bitacc_replace. Native compatibility must be explicit; report required delegations for root integration if scalar helpers cannot run Native.
- [ ] Write and run semantic tests that fail on absent rules/registrations before implementing; save RED command/status/log.
- [ ] Implement scalar-correct rules and missing sum/min/int_to_bits native entries; preserve registered behavior.
- [ ] Verify normal, boundary, error, branch cases and the existing rewrite tests; save GREEN logs and source hashes. Missing six use contract expectations, not a claimed original oracle.
- [ ] Independent review and fix findings before marking accepted.

## Task 2: Text and stable sort rules

Files owned: create spectec/lib/rewrite/translate/builtin_text_sort.ml; modify spectec/targets/p4/builtins/texts.ml and lists.ml; create spectec/test/rewrite/test_builtin_text_sort.ml and text/sort implementation evidence.
Interface: same `rules ~scalars ~orig ~sym name` returning option; own text_to_int, split_text, sort_. Keep correct Native behavior distinct from structural Analysis; root owns to_maude delegation edits unless separately coordinated.
- [ ] Write and run failing semantic cases for stable ties, empty/singleton sorting, split boundaries/errors and local integer parser boundary/prefix behavior.
- [ ] Implement stable sorting and typed text splitting companions, analysis text parser matching the pinned local OCaml behavior, and both scalar paths without overlapping native delegations.
- [ ] Validate split empty fields and invalid separators, parse overflow and exception partiality; save red/green evidence.
- [ ] Independent review; preserve existing registered text functions and their separate known mismatches.

## Task 3: eBPF opaque and callback rules

Files owned: create spectec/lib/rewrite/translate/builtin_ebpf.ml and spectec/test/rewrite/test_builtin_ebpf.ml. Coordinate any necessary opaque encoding/equality edits in to_ctrs.ml, to_maude.ml and target export interfaces with root before editing.
Interface: same rule function; own init_objectState, init_archState, eval_extern_function_call, eval_extern_method_call. Encode exact local target payloads rather than replacing callbacks with abstract constants.
- [ ] Establish failing tests on actual reductions for all source branches listed in opaque/evidence.md.
- [ ] Add injective state representations (CounterArray, PacketIn bits/cursor, TableImplementation, arch unit), exact callback names/order and context/ARCH threading. Preserve native machine-int conversions/overflow wherever semantically observable.
- [ ] Add opaque start-value bridge/equality only as needed to faithfully compare the same source values; no alpha quotient, success-only restriction, or invented external behavior.
- [ ] Validate initialization failures, verify true/false and unsupported calls, missing objects, packet short/success/errors and counter update/no-op, and external packet input. Independent review.

## Task 4: Integration and pre/post global inventory

Root-owned files: builtin.ml, spectec/test/rewrite/dune, coordinated Native delegations; new sweeps/builtin-rules-20261215/ and evidence outputs.
- [ ] Before any production edits freeze actual HEAD binary, ordered 103 specs, scope and command/tool/source hashes.
- [ ] Wire the three module dispatches; eliminate Native overlap (notably current decimal-only text_to_int delegation) while retaining Analysis rules.
- [ ] Build/test compiled pipeline; check all 50 declarations, all 15 requested rule heads, and six new native registrations. Cross-review all implementation evidence.
- [ ] Regenerate all scoped 868 pre/post slices and actual termination feeds. Compare against both same-HEAD baseline and original published feed provenance. Recompute dependencies and aliases. Investigate every change outside original 47 and every unexpected unchanged candidate.
- [ ] Regroup globally by byte-identical post-patch slice; verify unique total membership 868 and track old-to-new group intersections, split/merge/representative changes.

## Task 5: Remeasure, merge, paper

- [ ] In a new tmux run use inherited six tools, 1800-second checker/2400-second wall, 32 GiB reporting/memory enforcement and source retry settings; no normalization for CRC; retain 240-second Maude load allowance.
- [ ] Rerun all changed termination feeds (47 implies 282 pairs only if verified) and all affected post-patch CRC groups; expand to all members.
- [ ] Save per-job commands/status/logs, raw vs reported results, resource usage and all input/binary/spec/tool/config hashes. Never normalize a resource limit to FALSE.
- [ ] Assemble a new measurement snapshot with exactly 5208 scoped termination pairs and exactly one CRC member row per scoped definition; reuse only verified unchanged results. Adapt hard-coded old assembler assumptions to new paths/counts.
- [ ] Update paper tables/text/evidence references, preserving source-call denominator and known FALSE attribution. Validate tables against new results and build a new PDF without overwriting the retained baseline.
- [ ] Whole-change independent review, preservation checks, and honest final accounting of unresolved/failed jobs.
