# CRC 성공의 적용 범위

The fixed target set contains 301 YES groups (302 definitions) and 93 MAYBE groups (96 definitions). All 394 selected result records and raw transcripts were located and hashed by `inspect_crc.py`; the detailed index is [crc-records.json](crc-records.json).

All **301 YES transcripts say “The specification is locally-confluent.”**, not “The specification is confluent.” None prints “The module is therefore Church-Rosser.” Of these groups, **235** report sort-decreasingness; **66** leave sort-decreasingness obligations. These are still correctly recorded as CRC YES by the existing result parser, whose positive token includes local confluence (`spectec/lib/rewrite/mfe.ml:209–219`). The audit does not change that measurement result.

The MFE implementation at `spectec/tools/mfe/src/mfe.maude:824–864` separately combines critical-pair status, termination status and sort-decreasingness. The selected local-confluence messages alone cannot discharge those other obligations. Operational termination of each conditional system is **unverified**, and the source termination audit / separate termination TRS proofs are not substituted for it. This audit does not rerun the completed paper Section 4.5 work.

Each transcript also contains a **ChC** caveat saying sufficient completeness, termination and Church-Rosser properties still need checking. This is a coherence-check message, not evidence that sufficient completeness is itself necessary for confluence; keep the properties separate. “chc=YES” only records the corresponding ChC success criterion.

The source-rule table is separately scoped to ground finite value inputs of the original definitions, with explicit domain/dependency assumptions. It is not a proof of global confluence for the generated CTRSs, open terms, arbitrary rewrite positions, or unrelated definitions in a slice. Translation soundness, generic specialization preservation, builtin modeling, and hidden state are not established just by CRC success.

Source provenance: all 103 `.spectec` files are byte-identical across current P4 sources, both selected CRC run snapshots, and the previous audit navigation snapshot. All 20 captured inputs named by `inputs/sources.json` have matching hashes. See [source-hashes.json](source-hashes.json) and [crc-summary.json](crc-summary.json).
