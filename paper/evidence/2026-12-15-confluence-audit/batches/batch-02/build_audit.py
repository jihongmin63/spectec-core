#!/usr/bin/env python3
"""Render the batch-02 source audit. Writes only beside this file."""
import json
import re
from pathlib import Path

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[4]
A = json.loads((HERE / "assignment.json").read_text())
SCOPE = ("Closed ground SpecTec source calls with constructor-normal-form arguments of the declared sorts, "
         "including raw typed map pair sequences with duplicate keys, "
         "including reductions of the source rule's conditions and right-hand side. "
         "TRUE asserts a unique reachable source normal form and joinability of all such reductions; "
         "it does not assert confluence for arbitrary translated/open CTRS terms or accepted P4 reachability.")
BASE = ["unique parsing of declared source constructors and finite ground inputs",
        "equality and arithmetic tests have classical deterministic results",
        "otherwise excludes every preceding feasible clause"]


def proof(i, rep):
    """Return a source-specific argument, dependencies, and proof status."""
    d = list(BASE)
    if i == 0:
        return ("The absent optional annotation, empty list with a present annotation, and nonempty list with a present annotation are disjoint shapes. Each branch constructs exactly one list; there is no same-input overlap to join.", d)
    if i in (1, 2, 5, 6, 7, 9):
        detail = {
            1:"GLOBAL and BLOCK are distinct cursor tags; the identifier projection and nonmembership test bind a unique name and Boolean, and add_map then fixes the updated callable environment.",
            2:"GLOBAL and BLOCK are distinct cursor tags; the nonmembership test selects feasibility, and add_map uniquely fixes the updated overloaded callable environment.",
            5:"The single parser-state clause checks nonmembership and updates one block state map; it has no competing source clause.",
            6:"The single GLOBAL type-definition clause updates one map; no cursor alternatives overlap.",
            7:"BLOCK and LOCAL are disjoint cursor constructors, and each updates exactly its own type map.",
            9:"GLOBAL, BLOCK and LOCAL are disjoint cursor constructors. LOCAL first decomposes the innermost frame uniquely; each feasible branch checks absence and adds the value to exactly one map."
        }[i]
        d += ["$add_map is single-valued on source maps", "$dom_map and $in_set are single-valued where tested"]
        return (detail + " A false guard merely removes a derivation; it creates no alternative result.", d)
    if i in (3, 4, 8, 10):
        detail = {3:"The sole constructor-definition clause updates GLOBAL.CONSTRUCTOR with one add_map result.",
                  4:"Empty parallel lists return the input context; nonempty parallel lists split uniquely into heads and tails and compose add_constructorDef_i in fixed order.",
                  8:"Empty parallel lists return the input context; nonempty lists split uniquely and recurse after the unique add_type_i update.",
                  10:"Empty parallel lists return the input context; nonempty lists split uniquely and recurse after the unique add_var_i update."}[i]
        d += ["$add_map is single-valued on source maps", "induction on the finite parallel-list length"]
        return (detail + " Unequal lengths are outside successful clauses, not a second answer.", d)
    if i == 11:
        d += ["unique extraction of the input compile-time-knownness field", "induction on the finite cast list"]
        return ("The empty cast list returns the expression; a cons list constructs one cast with the uniquely extracted knownness field and recurses on its strict tail. The two list shapes cannot overlap, so every successful derivation has the same nested cast.", d)
    if i == 12:
        d += ["$id_of_parameterIR is single-valued for each parameter"]
        return ("There is one clause: each parameter is mapped in order to its identifier, then paired with the fixed input name. A pointwise unique identifier projection makes the entire callable ID unique.", d)
    if i == 13:
        return ("An empty cast chain preserves the current type and an inhabited chain returns its unique head and tail. Those shapes are disjoint and no premises can choose another result.", d)
    if i in (14, *range(19, 27)):
        which = "values" if i == 14 else "keys"
        return (f"The sole generic map-pattern clause projects the ordered {which} from one concrete sequence of key:value pairs. Its type instantiation changes element sorts but not the projection; no alternate clause competes. If maps are identified extensionally as unordered sets, this record concerns the supplied concrete source representation.", d + ["the input map has a fixed concrete pair sequence"])
    if i == 15:
        return ("The empty text list yields the empty text; a cons list prepends its fixed head to the recursive result of its strict tail. Constructor disjointness and induction give one concatenation.", d + ["text concatenation is single-valued", "induction on list length"])
    if i in (16, 17):
        d += ["text indexing is single-valued for valid indices", "induction on n_len minus n for 0 <= n <= n_len"]
        return (("The wrapper makes exactly one call to contains' with index zero and the fixed input length." if i == 16 else "At n = n_len the result is false. For n < n_len, character equality and inequality are complementary: a match returns true, otherwise recursion advances the index. The base and guarded steps cannot both fire.") + " Invalid index/length combinations may lack a result but cannot produce two.", d)
    if i == 18 or i in (120, 121, 122, 123, 124):
        detail = {18:"The one typed-expression pattern projects its unique knownness field.",
                  120:"The switch case with a block and the case without a block have distinct syntax; both project the fixed label.",
                  121:"The sole table-action pattern projects the one reference field.",
                  122:"The sole table-entry pattern binds the unique optional priority field.",
                  123:"The one typed-expression pattern projects its unique type field.",
                  124:"The one typed-lvalue pattern projects its unique type field."}[i]
        return (detail + " There is no feasible competing projection or nonjoinable peak.", d)
    if i in (*range(27, 46),):
        if i == 28:
            detail = "The sole empty_constraint rule pairs every input type ID with UNKNOWN in input order."
        elif i == 44:
            detail = "The sole empty_strictness rule pairs every input type ID with STRICT in input order."
        elif i == 31:
            detail = "The sole empty_instContext rule builds the fixed empty GLOBAL, BLOCK and LOCAL records, then combines them with an empty PATH; each field is bound by one premise in sequence."
        elif i == 42:
            detail = "The sole empty_set rule returns the literal empty element sequence inside set braces."
        else:
            detail = f"The sole {rep} rule delegates to empty_map at this definition's fixed key and value sorts, so it selects the same empty pair set on every evaluation."
        extra = [] if i in (28, 42, 44) else ["$empty_map is the fixed empty pair set where used"]
        return (detail + " No second rule head applies to the same input.", d + extra)
    if i in (47, 48, 50, 79):
        detail = {47:"The one enter rule prepends exactly one empty frame to the unique LOCAL.FRAMES field.",
                  48:"The one path-enter rule appends the supplied ID to the unique PATH field.",
                  50:"The sole exit rule requires a nonempty frame list, whose head and tail are unique; it writes that tail. An empty list is simply outside its successful domain.",
                  79:"GLOBAL, BLOCK and LOCAL cursor tags are disjoint. GLOBAL resets both lower layers, BLOCK resets only LOCAL, and LOCAL returns the input; each reset uses fixed empty constructors."}[i]
        return (detail + " No two feasible rules produce divergent contexts.", d + ["record-field update is single-valued", "empty context helpers are single-valued where called"])
    if i in (49, 74):
        op = "disjunction from false" if i == 49 else "conjunction from true"
        return (f"The empty Boolean list gives the fixed identity; a cons list combines the fixed head with the unique result on its tail by {op}. The shapes are disjoint and induction gives one Boolean.", d + ["Boolean operations are single-valued", "induction on list length"])
    if i == 51:
        return ("The only rule decomposes the two concrete pair sequences, then calls adds_map once with the second sequence's keys and values. With functional adds_map, the output pair set is unique; no competing source clause exists.", d + ["$adds_map is single-valued on source maps"])
    if 52 <= i <= 61:
        return (f"For the {rep} specialization, both input lists empty yields empty. On nonempty aligned lists the fixed head Boolean is either true (keep the element) or false (drop it); those guards are complementary, and recursion uses strict tails. Mismatched lengths have no successful rule, not two results.", d + ["Boolean negation is classical", "induction on the two finite lists"])
    if i == 62:
        return ("Dotted names only consult GLOBAL. For bare names, GLOBAL, BLOCK and LOCAL cursors are distinct; BLOCK's found and absent lookup premises are mutually exclusive, with absence delegating to GLOBAL. LOCAL delegates to BLOCK. The callableDef specialization of find_non_overloaded is proved below from its finite-list filter, so no precedence branch can yield two triples.", d + ["$find_non_overloaded<callableDef> is source-proved in this batch", "option absence and presence are exclusive"])
    if i == 63:
        return ("The empty list returns absent. A singleton annotation either has name 'name' or does not; equality and inequality exclude overlap. For a longer list, the last annotation's absent and present finder results select opposite branches; the fallback otherwise rule excludes all earlier feasible rules. Recursive calls shorten the list.", d + ["$name is single-valued", "option presence and absence are exclusive", "induction on annotation-list length"])
    if i in (64, 65, 66):
        return (f"For this concrete value type, the first rule can return only the uniquely computed single pair from find_non_overloadeds; otherwise returns absent only when that premise is infeasible. The two clauses are exclusive by otherwise. Multiple matches may make the pair premise fail but do not create another output.", d + ["$find_non_overloadeds is single-valued for this instantiation", "otherwise has failure-complement semantics"])
    if i in (67, 68, 69):
        return (f"For this concrete value type, the empty map sequence returns empty. On a pair-list cons, the callable ID has one name; matching the requested name keeps the head and a different name drops it. The equality/inequality guards exclude overlap and the recursive tail is strictly shorter.", d + ["callable-ID name decomposition is unique", "induction on concrete pair-list length"])
    if i == 70:
        return ("Bare and dotted prefixed-name constructors are disjoint, and both use the same one GLOBAL.TYPE lookup. Given a functional find_map, each input has at most one option result.", d + ["$find_map is single-valued on source maps"])
    if i == 71:
        return ("A dotted name consults GLOBAL directly. For bare names, cursor tags partition GLOBAL, BLOCK and LOCAL; each nearer found lookup and absent fallback is selected by mutually exclusive option results. The fixed search order LOCAL then BLOCK then GLOBAL yields at most one value.", d + ["$find_map and $find_maps are single-valued", "lookup absence and presence are exclusive"])
    if i in (72, 73, 108, 109):
        detail = {72:"Absent initializer returns empty; a present '=' initializer returns its unique declaration list.",
                  73:"Bare and dotted names are different constructors; the dotted case adds one fixed dot to the input name.",
                  108:"An unqualified non-type name and the explicitly prefixed _ID name are disjoint syntax forms; each projects the unique name into its corresponding tag.",
                  109:"An unqualified type name and the explicitly prefixed _TID name are disjoint syntax forms; each projects the unique name into its corresponding tag."}[i]
        return (detail + " Consequently every feasible derivation has the same result.", d + (["$name is single-valued"] if i in (108,109) else []))
    if 75 <= i <= 78:
        return (f"The sole in_set rule for the {rep} element sort tests membership against the fixed concrete element sequence. Membership has a single Boolean result, and no second source clause competes.", d + ["sequence membership is single-valued"])
    if i in (80, 110, 111):
        detail = ("init_ prepends predecessor n-1 to its recursive list of earlier naturals" if i == 80
                  else f"{rep} prepends the fixed input element to its recursive list of copies")
        return (f"At zero {rep} returns empty; at nonzero it computes the unique predecessor and {detail}. Zero and nonzero are exclusive, so induction gives one sequence.", d + ["natural subtraction is single-valued", "induction on input natural"])
    if i == 81:
        return ("The D, S, W and V integer-value constructors are distinct. Each branch either projects its stored integer or applies bitstr_to_int once; assuming that builtin is functional, a single input cannot choose different integer results.", d + ["$bitstr_to_int is single-valued"])
    if i in (82, 83, 84):
        detail = {82:"The single HEADER clause replaces its unique validity flag with false and preserves the fields.",
                  83:"The HEADER_UNION clause maps invalidate_value pointwise over its finite fields. The grouped invalidate_value member has HEADER and HEADER_UNION alternatives with disjoint outer tags; each delegates to its corresponding unique invalidator.",
                  84:"The sole HEADER clause projects the fixed validity flag."}[i]
        return (detail + " Thus each member has at most one successful result.", d + (["$invalidate_value is single-valued on each finite nested field", "induction on finite value structure"] if i == 83 else []))
    if i == 85:
        return ("A concrete EXTERN_METHOD pattern returns true; the fallback returns false only otherwise. Constructor matching and the fallback cannot both derive, so the predicate is single-valued for any typed method definition.", d)
    if i in (86, 99, 100):
        return ("The optional input is either absent eps or a present value of its declared element sort. These constructors are disjoint; the two rules return their fixed Boolean or sequence results, respectively.", d)
    if 87 <= i <= 93:
        return (f"The {rep} specialization has exactly true and false Boolean heads. They are disjoint constructors and return the corresponding fixed argument without premises; every typed input has one branch and no root peak.", d)
    if i == 94:
        return ("The text sequence has exactly three disjoint length classes: zero, one and at least two. The first two return fixed text; the last inserts one separator after the head and recurses on a shorter nonempty tail. Induction gives one joined text.", d + ["text concatenation is single-valued", "induction on list length"])
    if i in (95, 96):
        detail = "The divisor is either zero, yielding absent, or nonzero, yielding one arithmetic remainder; the tests are complements." if i == 95 else "The only rule invokes modulo with the fixed nonzero divisor 42; its single result binds the output."
        extra = ["$modulo is single-valued for the fixed nonzero divisor"] if i == 96 else []
        return (detail + " No same-input divergent answer is feasible.", d + ["integer remainder is single-valued"] + extra)
    if i == 97:
        return ("The named annotation case requires a matching 'name' token and quoted text. The eps fallback applies only otherwise, so it cannot overlap a successful extraction. Unique token parsing and $name give one option result.", d + ["$name is single-valued"])
    if i == 98:
        return ("If int_of_integerValue yields a natural, the first clause returns that unique n; otherwise returns absent. The otherwise guard excludes overlap, including negative integer representations.", d + ["$int_of_integerValue is single-valued", "integer-to-natural membership is unambiguous"])
    if 101 <= i <= 107:
        if i == 105:
            detail = "The ordinary EXTERN_METHOD and EXTERN_METHOD ABSTRACT syntax forms are distinct and both project their sole parameter-list field."
        elif i == 107:
            detail = "The only TABLE_APPLY rule returns eps, independent of the input's other fields."
        else:
            detail = f"The sole {rep} clause projects the unique parameter-list field of its declared callable constructor."
        return (detail + " No alternate feasible clause selects another list.", d)
    if i in (112, 113, 114, 115):
        if i in (112, 113):
            helper = "$replace_text'" if i == 112 else "$replace_text_except'"
            return (f"The sole {rep} wrapper calls {helper} with index 0 and the unique initial text length. A single-valued helper gives exactly one result.", d + [f"{helper} is single-valued"])
        mode = "replaces a matching indexed character" if i == 115 else "replaces a nonmatching indexed character"
        return (f"For {rep}, the base n=n_len returns the current text; the step requires n<n_len and thus cannot overlap the base. Its fixed ite test {mode}, then increments the index. Unique indexing, text update and induction on n_len-n give one result on valid indices. Out-of-range indices may be stuck but never branch.", d + ["text indexing/replacement is single-valued", "$ite<text> is single-valued", "induction for 0 <= n <= n_len"])
    if i in (117, 118, 119, 46):
        if i in (117, 46):
            position = "the prefix from index zero" if i == 117 else "the suffix from the uniquely computed final start index"
            return (f"The true {rep} rule checks the length bound and equality of {position}; false is guarded by otherwise. These choices are exclusive even when the candidate affix is longer than the text.", d + ["text length and slicing are single-valued"])
        check, builtin = ("$starts_with", "$strip_prefix") if i == 118 else ("$ends_with", "$strip_suffix")
        return (f"The recursive {rep} rule requires a nonempty affix and a true {check} result; otherwise returns the unchanged text only when that rule is infeasible. A faithful {builtin} removes the fixed nonempty affix, making the recursive text shorter. This is locally exclusive but the builtin is unresolved.", d + [f"{check} is single-valued", f"{builtin} is single-valued and removes the stated affix", "induction on text length"])
    if i == 116:
        return ("The empty constraint returns empty. A cons entry has disjoint KNOWN AS and UNKNOWN constructors; KNOWN projects its type, while UNKNOWN requires one LAX lookup and supplies BOOL. In each feasible case recursion consumes the tail, so induction fixes the resulting map sequence. A STRICT or absent lookup can block an UNKNOWN entry but cannot yield another answer.", d + ["$find_map is single-valued", "induction on finite constraint sequence"])
    if i == 125:
        return ("Reference, member access, index, slice and plus-width lvalue constructors are distinct. The reference case is direct; each other case recursively converts the unique base lvalue and preserves its fixed index/member. Structural induction on the finite lvalue tree gives at most one expression option; an unconvertible base only blocks derivation.", d + ["induction on finite typed-lvalue structure"])
    if i == 126:
        return ("The empty field list returns empty. For a cons, head-name equality updates that first field and stops; inequality preserves the head and recurses on the tail. The complementary tests exclude overlap, and induction fixes the result.", d + ["name equality is single-valued", "induction on field-list length"])
    if i == 127:
        return ("The empty field list returns empty. On a cons, equal field name preserves the head; unequal name permits a single HEADER decomposition, flips its validity to false, and recurses. Equality and inequality exclude overlap; a nonheader unequal field may be stuck but not ambiguous.", d + ["induction on field-list length"])
    if i == 128:
        return ("INT without width, INT with width, BIT and VARBIT are distinct integer-type forms. Each rule directly returns absent or the unique embedded width; no guards or recursive alternatives exist.", d)
    if i in (129, 130):
        if i == 130:
            return ("The wrapper has one rule: it accepts only a helper result with an empty residual bit list, then projects the updated value. If the helper is single-valued, a fixed input yields at most one such value; excess bits merely block a result.", d + ["$write_value_from_bits' is single-valued"])
        return ("All four mapped helper definitions were checked separately: write_value_from_bits' branches on disjoint value constructors (B, W, S, V, STRUCT, HEADER, enum, ARRAY, HEADER_STACK), with V width zero versus positive excluded by guards; write_values_from_bits' and write_value_fields_from_bits' split empty versus cons and thread the unique residual bits through strict tails; write_value_field_from_bits' has one field pattern and delegates once. Functional bit conversion and slicing plus structural induction on the value/list trees give one pair (updated value, residual bits) whenever feasible. Insufficient bits block a branch; they do not create a second result.", d + ["$int_to_bitstr, $bits_to_int_signed, $bits_to_int_unsigned are single-valued", "bit-list slicing is single-valued", "induction on finite value and field/list structure"])
    raise AssertionError((i, rep))


def source_clauses(path, symbol):
    lines = (ROOT / path).read_text().splitlines()
    starts = [j for j, line in enumerate(lines) if re.match(r"^\s*def\s+" + re.escape(symbol) + r"(?:<|\(|\s|$)", line)]
    return lines, starts


def normalization(i):
    """Finite source reduction measure or acyclic helper closure for a TRUE row."""
    if i in (11, 15, 49, 52, 53, 54, 55, 56, 57, 58, 59, 60, 61, 63, 67, 68, 69, 74, 80, 94, 110, 111, 126, 127):
        return "Every recursive call consumes a strict finite list tail; closed subcalls terminate by length induction."
    if i in (16, 17, 114, 115):
        return "The fixed bound n_len is never increased and the recursive index grows by one; the nonnegative gap n_len-n decreases."
    if i == 62:
        return "Lookup can descend only LOCAL to BLOCK to GLOBAL, while the non-overloaded list search consumes a finite pair-list tail."
    if i in (64, 65, 66):
        return "The only helper searches a finite pair list with a strict-tail recursion; the wrapper itself has no recursion."
    if i == 83:
        return "Each recursive invalidation reaches a proper nested field of a finite ground value; the value-tree size decreases."
    if i == 125:
        return "Every recursive conversion reaches a proper base lvalue of the finite input tree."
    if i in (96,):
        return "The only helper is modulo on fixed divisor 42, whose nonzero arithmetic branch has no recursion."
    if i in (112, 113):
        return "The wrapper calls its prime helper once; that helper's fixed-bound index gap decreases on every recursive step."
    if i in (27, 29, 30, 31, 32, 33, 34, 35, 36, 37, 38, 39, 40, 41, 43, 45, 47, 79):
        return "The helper chain consists only of fixed empty constructors and record construction, with no recursion."
    return "The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly."


UNRESOLVED = {
    **{i: "$add_map is only shown deterministic after conversion to a finite functional Map.Make value, while raw typed duplicate-key map pair sequences lack a checked normalization contract" for i in range(1, 11)},
    51: "$adds_map is only shown deterministic after conversion to a finite functional Map.Make value, while raw typed duplicate-key map pair sequences lack a checked normalization contract",
    70: "$find_map is only shown deterministic on Map.Make values, while raw typed duplicate-key map pair sequences lack a checked normalization contract",
    71: "$find_map and $find_maps are only shown deterministic on Map.Make values, while raw typed duplicate-key map pair sequences lack a checked normalization contract",
    81: "$bitstr_to_int is a builtin declaration with no source rule proof in this batch",
    98: "$int_of_integerValue depends on unproved $bitstr_to_int",
    116: "$find_map is only shown deterministic on Map.Make values, while raw typed duplicate-key map pair sequences lack a checked normalization contract",
    118: "$strip_prefix is a builtin declaration with no source rule proof in this batch",
    119: "$strip_suffix is a builtin declaration with no source rule proof in this batch",
    129: "bit conversion builtins have no source rule proofs in this batch",
    130: "$write_value_from_bits' depends on unproved bit conversion builtins",
}
NAME_PATH = "sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec"
HELPER_PROOFS = {
    12: ("$id_of_parameterIR has one nonrecursive source rule projecting the unique id field of each parameter; its pointwise application terminates on the finite parameter list.",
         ["sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.2-type-callable-aux.spectec:7"]),
    31: ("$empty_typeDefEnv has one nonrecursive source rule delegating to $empty_map<typeId,typeDefIR>, whose literal empty result is proved in this batch.",
         ["sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.01-static-env.spectec:20"]),
    **{i: ("$name has ten disjoint, nonrecursive constructor clauses: _ID and _TID project text, and eight distinct keywords return fixed spellings. Thus this dependency terminates with one normal form on every typed name.",
            [f"{NAME_PATH}:{n}" for n in range(17,27)]) for i in (63,97,108,109)},
}

records, sections = [], []
intro = ["# Batch 02 original-source confluence audit", "",
         "Scope: closed ground SpecTec source calls with constructor-normal-form typed arguments. Raw typed map pair sequences, including duplicate keys, remain in scope as concrete inputs; no accepted-P4-program invariant is presumed. TRUE means the selected source branch and all its RHS/condition helper reductions terminate at one normal form, so reductions from the same call join there. UNKNOWN marks unresolved dependency closure or proof. This does not establish global translated CTRS confluence, deterministic-CTRS side conditions, or reachability from accepted P4 programs. A stuck input is not a nonconfluence witness.", "",
         "Proof method: distinct constructors or complementary guards choose at most one feasible root rule; `otherwise` excludes earlier successful rules. Ground arguments have no internal redexes. Resolved source helpers and primitive operations normalize uniquely, and the per-section measure rules out infinite RHS/condition reduction. Thus independent reductions within the chosen RHS commute to the same normal form. Builtin single-valuedness is never inferred from CRC YES; unresolved builtins force UNKNOWN.", "",
         "Map dependency check: `spectec/targets/p4/builtins/maps.ml:45-80` implements lookup and addition on OCaml `Map.Make` values, so its calls are functional after conversion. The present source domain includes raw typed pair sets with duplicate keys. The conversion and duplicate-key normalization contract for those raw inputs was not closed here; all assigned rules that require these builtins remain UNKNOWN. This does not affect direct source projections such as `$dom_map`, which inspect the given concrete pair sequence without calling `Map.Make`.", ""]
for i, group in enumerate(A):
    rep = group["representative"]
    reason, deps = proof(i, rep)
    unresolved = UNRESOLVED.get(i)
    if unresolved:
        deps.append("UNRESOLVED: " + unresolved)
        reason += " Local head/premise analysis does not complete a source result uniqueness proof because " + unresolved + "."
    verdict = "UNKNOWN" if unresolved else "TRUE"
    if verdict == "TRUE":
        reason += " Normalization/joinability: " + normalization(i)
    refs = []
    member_notes = []
    for member in group["members"]:
        sym = member["symbol"]
        sm = group["source_maps"][sym]
        path = sm["source"]["path"]
        line = sm["source"]["line"]
        lines, starts = source_clauses(path, sm["source_symbol"])
        assert line - 1 in starts, (rep, sym, path, line)
        refs.extend(f"{path}:{j+1}" for j in starts)
        snippets = []
        for j in starts:
            end = j + 1
            while end < len(lines) and not re.match(r"^\s*(?:def|dec|builtin\s+dec|syntax|rule|;;)", lines[end]):
                end += 1
            snippets.append(" ".join(x.strip() for x in lines[j:end] if x.strip()))
        member_notes.append((sym, sm["source_symbol"], sm["mapping"], path, starts, snippets))
    refs = list(dict.fromkeys(refs))
    helper = HELPER_PROOFS.get(i)
    if helper:
        refs.extend(helper[1])
        deps.append(helper[0])
        reason += " Dependency closure: " + helper[0]
    crc = (f"CRC tool result {group['tool_result']}; separate termination indicator "
           f"{','.join(sorted(set(m['termination_yes'] for m in group['members'])))}; "
           "the parent transcript audit reports locally-confluent text for CRC YES only; "
           "sort-decreasing success, sufficient completeness, operational termination, "
           "Church-Rosser conditions, and global CTRS confluence unverified here")
    rec = {"representative":rep, "verdict":verdict, "scope":SCOPE,
           "reason":reason, "source_refs":refs, "dependencies":deps,
           "evidence":"evidence.md", "counterexample":None,
           "classification":"unresolved" if unresolved else "no_counterexample", "crc_conditions":crc}
    records.append(rec)
    sections += [f"## {rep}", "", f"Verdict: **{verdict}**, for closed ground source-call confluence on the stated typed domain. Tool: {group['tool_result']}. {crc}.", "", f"{'Local argument' if unresolved else 'Proof'}: {reason}", "", "Dependencies: " + "; ".join(deps) + ".", "", "Original member mappings and rule clauses:", ""]
    for sym, source_sym, mapping, path, starts, snippets in member_notes:
        sections.append(f"- `{sym}` → `{source_sym}` ({mapping}) at `{path}:{starts[0]+1}`. All its source clauses: " + " | ".join(f"L{j+1} {snippet}" for j, snippet in zip(starts, snippets)))
    if helper:
        sections += ["", "Dependency closure: " + helper[0] + " Sources: " + ", ".join(f"`{ref}`" for ref in helper[1]) + "."]
    peak = ("The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies."
            if verdict == "TRUE" else
            "No admissible same-input, two-result nonjoinable peak was constructed. The unresolved dependency prevents closing the source uniqueness argument; stuck inputs or distinct intermediate reducts do not establish FALSE.")
    sections += ["", "Overlap and joinability: " + peak, ""]

assert len(records) == 131
assert sum(len(g["members"]) for g in A) == 135
(HERE / "results.jsonl").write_text("".join(json.dumps(r, ensure_ascii=False) + "\n" for r in records))
(HERE / "evidence.md").write_text("\n".join(intro + sections))
print(f"wrote {len(records)} records, {len(sections)} evidence lines")
