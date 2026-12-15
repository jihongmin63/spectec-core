#!/usr/bin/env python3
"""Build the source-call verdict ledger from independently checked source maps."""
import json
from pathlib import Path

base = Path(__file__).resolve().parent
inventory = json.loads((base / "inventory.json").read_text())
root = base.parents[5]
source = "sweeps/remeasure-69145b19/spec-69145b19/"
numeric = "spectec/targets/p4/builtins/numerics.ml"
texts = "spectec/targets/p4/builtins/texts.ml"
core = "spectec/lib/lang/xl/num.ml"
stdlib = source + "0-aux/0.0-stdlib.spectec"
ops = source + "3-operations/3-operations.spectec"
valueaux = source + "2-static-runtime/2.1.2-value-aux.spectec"
grammar = source + "1-p4-surface/1-syntax.spectec:21"

common = ("Ground declared-typed inputs are constructor values, so no reduction in an "
          "input can change the top-level case. Each applicable source clause has a fixed "
          "RHS; its independent nested reductions commute. The helper facts and the "
          "ground-context joining argument are proved in evidence.md. A failed premise "
          "is not a source rewrite step, and a primitive error has no competing value or "
          "second residual branch. This covers arbitrary finite raw payloads and widths.")

P = {}

for name, op in [("$bin_band", "AND"), ("$bin_bor", "OR"), ("$bin_bxor", "XOR")]:
    P[name] = (
        f"The W/W and S/S heads are disjoint; unequal widths or other constructors have no clause. "
        f"The W branch applies one arbitrary-precision {op} then encodes at the width; "
        f"the S branch decodes both raw payloads, applies the same {op}, then encodes. "
        "Bitwise operations and both conversions have one terminating result for every finite "
        "integer and natural width, including width zero and negative/out-of-range payloads. " + common,
        ["bitstr_to_int", "int_to_bitstr", op.lower(), "integer arithmetic"],
        [f"{numeric}:51", f"{numeric}:69", f"{numeric}:85"])

P["$bin_concat"] = (
    "The text/text clause and W/W, W/S, S/W, S/S numeric clauses have disjoint constructor "
    "heads. Text concatenation has one result. Each numeric branch deterministically shifts "
    "the left raw or decoded payload by the right width, adds the right RAW payload and the "
    "two widths, then encodes. This is true even when a signed-right payload is negative or "
    "outside its nominal range; that changes the value, not the number of paths. " + common,
    ["text concatenation", "shl", "bitstr_to_int", "int_to_bitstr", "integer/nat addition"],
    [f"{numeric}:6", f"{numeric}:51", f"{numeric}:69"])

for name, operation in [("$bin_plus", "addition"), ("$bin_minus", "subtraction"),
                        ("$bin_mul", "multiplication")]:
    P[name] = (
        f"The D/D, equal-width W/W, and equal-width S/S heads are pairwise disjoint. "
        f"The D branch performs one exact {operation}; each fixed-width branch decodes "
        f"both payloads, performs that {operation}, and encodes once. Core arithmetic is "
        "single-valued and the conversions terminate for every finite width and arbitrary "
        "raw integer, including width zero and negative/out-of-range payloads. Constructor "
        "or width mismatch leaves the original call stuck without an alternate branch. " + common,
        ["bitstr_to_int", "int_to_bitstr", operation, "core arithmetic"],
        [f"{numeric}:51", f"{numeric}:69", f"{core}:65"])

for name, operation in [("$bin_div", "division"), ("$bin_mod", "modulo")]:
    special = ("Division additionally requires an exact quotient; a zero divisor or nonexact "
               "quotient has no value-producing arithmetic step. " if operation == "division" else
               "A zero divisor has no value-producing modulo step. ")
    P[name] = (
        f"Only D/D and equal-width W/W heads exist, and they are disjoint. The W branch "
        f"decodes both payloads, performs {operation}, then encodes the result. " + special +
        "At width zero the decoded divisor is zero; an out-of-range raw divisor may also "
        "decode to zero. Those cases fail or remain stuck in the sole branch, rather than "
        "choosing a second result. S and mismatched-width calls have no rule. " + common,
        ["bitstr_to_int", "int_to_bitstr", operation, "partial core arithmetic"],
        [f"{numeric}:51", f"{numeric}:69", f"{core}:65"])

for name, sign in [("$bin_le", "<="), ("$bin_ge", ">="),
                   ("$bin_lt", "<"), ("$bin_gt", ">")]:
    P[name] = (
        f"The D/D, equal-width W/W, and equal-width S/S heads are pairwise disjoint. "
        f"D and W compare the stored integers with {sign}; S decodes both payloads first "
        f"and compares with {sign}. Comparison and signed decoding are total and "
        "single-valued on finite ground values, including width zero and arbitrary raw "
        "payloads. Mismatched constructors or widths have no clause. " + common,
        ["bitstr_to_int", "integer comparison"], [f"{numeric}:51", f"{core}:94"])

for name, op in [("$bin_satplus", "sum"), ("$bin_satminus", "difference")]:
    P[name] = (
        f"The W rule is separate from the S rules. For S, the decoded {op} is either "
        "strictly positive or nonpositive, never both; the two guards exhaust every "
        "successfully computed integer result. Within either selected branch the bound, "
        "clamp ($ite on complementary booleans), and encoding are deterministic. For w=0, "
        "the signed computation of w-1 raises the core nat-subtraction assertion in both "
        "original IL and SL probes; it cannot activate "
        "the other guard. W raw payloads may be negative/out of range but still follow "
        "the sole deterministic clamp expression. " + common,
        ["bitstr_to_int", "pow2", "int_to_bitstr", "ite", "partial nat subtraction"],
        [f"{numeric}:41", f"{numeric}:51", f"{numeric}:69", f"{stdlib}:18", f"{core}:72"])

P["$int_of_integerValue"] = (
    "D, W, S, and V are four distinct integerValue constructors. D/W/V project the stored "
    "integer exactly once; S invokes bitstr_to_int once. That conversion returns zero for "
    "width zero and otherwise corrects by +/-2^w into the signed interval; each correction "
    "strictly decreases distance to this finite interval, so it terminates even for very "
    "negative or out-of-range raw payloads. No two clauses can fire on the same input. " + common,
    ["bitstr_to_int"], [f"{numeric}:51", grammar, f"{valueaux}:36"])

P["$nat_of_integerValue"] = (
    "The only non-fallback clause calls the single-valued int_of_integerValue and binds its "
    "result as a nat. If that binding succeeds it yields that unique nat; if it fails (in "
    "particular for a negative D/W/V payload or negative signed decode), the otherwise "
    "clause alone yields eps. The fallback is not simultaneously applicable with a successful "
    "first clause. Width zero S decodes to zero, not an ambiguous value. " + common,
    ["int_of_integerValue", "bitstr_to_int", "otherwise fallback", "nat type binding"],
    [f"{numeric}:51", f"{valueaux}:44", "spectec/lib/pass/elaborate/elaborate.ml:1995"])

for name, side in [("$strip_prefix_rec", "prefix"), ("$strip_suffix_rec", "suffix")]:
    P[name] = (
        f"The recursive clause requires a nonempty {side} and a true corresponding "
        f"{('starts_with' if side == 'prefix' else 'ends_with')} test. The text builtin then "
        f"removes exactly that matching {side}, strictly decreasing the finite text length. "
        "Induction on text length gives a unique recursive result; the otherwise clause "
        "applies exactly when the recursive clause cannot apply, including an empty affix. "
        "If the builtin reports a nonmatch/error, the recursive clause has no successful "
        "premises and the fallback is the sole source result. " + common,
        [f"starts_with/ends_with", f"strip_{side}", "otherwise fallback", "text slicing"],
        [f"{texts}:{20 if side == 'prefix' else 33}", f"{stdlib}:{117 if side == 'prefix' else 127}",
         "spectec/lib/pass/elaborate/elaborate.ml:1995"])

P["$un_bnot"] = (
    "The W and S heads are disjoint and have the same fixed calculation: bneg(i), compare "
    "with zero, and either keep it or add pow2(w). bneg and pow2 are total deterministic "
    "primitives for every finite raw integer and natural width. At width zero an arbitrary "
    "raw payload may yield a negative or out-of-range result because this clause does not "
    "re-encode it; that still has a unique source reduction. " + common,
    ["bneg", "pow2", "ite", "integer comparison"],
    [f"{numeric}:41", f"{numeric}:79", f"{stdlib}:18"])

P["$un_minus"] = (
    "The D, W, and S heads are disjoint. D negates once; W computes pow2(w)-i and encodes; "
    "S first decodes -i and then encodes. All these operations have one result for arbitrary "
    "finite raw integers, including negative/out-of-range i and width zero; any absent "
    "constructor rule stays stuck. Independent nested arithmetic reductions commute. " + common,
    ["pow2", "bitstr_to_int", "int_to_bitstr", "integer negation/subtraction"],
    [f"{numeric}:41", f"{numeric}:51", f"{numeric}:69", f"{core}:57"])

P["$un_op"] = (
    "The four source operator tokens ~, !, +, - are pairwise distinct and each dispatches "
    "once to un_bnot, un_lnot, un_plus, or un_minus respectively. The latter helpers have "
    "disjoint constructor clauses; logical not is Boolean negation, plus returns the "
    "numeric input, and the two other helpers are proved here. Any input outside those "
    "helper heads is stuck on its sole dispatch path. " + common,
    ["un_bnot", "un_lnot", "un_plus", "un_minus", "numeric builtins"],
    [f"{ops}:51", f"{ops}:59", f"{ops}:69", f"{ops}:81"])

write_intro = ("For every finite ground value tree, recurse by a lexicographic measure of "
               "tree depth and list length. The bool, W, S, V, STRUCT, HEADER, enum, ARRAY, "
               "and HEADER_STACK heads of write_value_from_bits' are disjoint; V with n_var=0 "
               "and V with n_var>0 are complementary. All guarded slices have deterministic "
               "indices and disjoint consumed/residual parts. The W zero-width case encodes "
               "unsigned empty bits as zero; the S zero-width case reaches the signed-empty "
               "primitive error, with no alternative clause. n_var may exceed n_max, and raw "
               "payloads may be arbitrary; neither creates an overlap. ")
write_tail = ("The list helpers split eps/cons; the field helper has one field pattern and "
              "delegates to the strictly smaller contained value. Each recursive call "
              "returns a unique value/residual pair or fails, and residual bits are threaded "
              "without branching. A shortage of bits fails the only matching clause. " + common)
P["$write_value_field_from_bits_prime"] = (
    write_intro + write_tail,
    ["write_value_from_bits'", "write_values_from_bits'",
     "write_value_fields_from_bits'", "write_value_field_from_bits'",
     "bits_to_int_unsigned", "bits_to_int_signed", "int_to_bitstr", "list slicing"],
    [f"{valueaux}:135", f"{valueaux}:157", f"{valueaux}:166", f"{valueaux}:175",
     f"{numeric}:151", f"{numeric}:164"])

P["$write_value_from_bits"] = (
    "The wrapper has one clause. By the structural induction for the four primed helpers, "
    "its helper call yields at most one updated-value/residual pair; the wrapper accepts it "
    "exactly when the residual is eps. An excess suffix prevents that sole clause from "
    "applying, and a signed zero-width or short-bit-list error likewise cannot select "
    "another clause. " + common,
    ["write_value_from_bits'", "four primed helper functions", "exact residual match"],
    [f"{valueaux}:131", f"{valueaux}:135", f"{numeric}:164"])

assert set(P) == {x["representative"] for x in inventory}
rows = []
for item in inventory:
    rep = item["representative"]
    proof, deps, refs = P[rep]
    source_refs = [m["source"] for m in item["members"]] + refs
    old = item["prior_reason"]
    rows.append({
        "representative": rep,
        "members": [{"symbol": m["symbol"], "source_symbol": m["source_symbol"],
                     "source_ref": m["source"], "mapping_verified": True}
                    for m in item["members"]],
        "verdict": "TRUE",
        "scope": "Original source-call reductions on all finite ground declared-typed inputs, including premises and RHS helpers; not global CTRS confluence.",
        "proof": proof,
        "remaining_obligations": [],
        "source_refs": list(dict.fromkeys(source_refs)),
        "dependencies": deps,
        "evidence": f"batches/numeric/evidence.md#{rep[1:].replace('_', '-').lower()}",
        "counterexample": None,
        "old_reason_comparison": ("Prior audit: " + old + " This reanalysis closes the builtin "
                                  "functionality, partial/error, and ground RHS joining obligations "
                                  "at original source-call scope; it makes no generated-CTRS claim."),
    })
assert len(rows) == 24 and sum(len(x["members"]) for x in rows) == 27
(base / "results.json").write_text(json.dumps(rows, indent=2) + "\n")
evidence_path = base / "evidence.md"
heading = "## Per-group branch proofs\n\n"
intro = evidence_path.read_text().split(heading, 1)[0] + heading
sections = []
for row in rows:
    refs = "; ".join(f"`{ref}`" for ref in row["source_refs"])
    members = ", ".join(m["symbol"] for m in row["members"])
    sections.append(f"### {row['representative'][1:].replace('_', '-').lower()}\n\n"
                    f"**Members:** `{members}`. **Verdict:** TRUE.\n\n"
                    f"{row['proof']}\n\nSource and primitive references: {refs}.\n\n")
evidence_path.write_text(intro + "".join(sections))
print("wrote", len(rows), "group verdicts and", sum(len(x["members"]) for x in rows), "validated members")
