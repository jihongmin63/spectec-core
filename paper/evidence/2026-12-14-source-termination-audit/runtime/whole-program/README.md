# Whole-program P4 reachability probe

The original audit counterexamples are finite **raw relation inputs**. This
probe asks a separate question: can direct self-instantiation of a control be
reached through a typechecked surface P4 program? It uses the already-built
`./spectecx` launcher, with no rebuild or changes to the specification.
The launcher points to `_build/install/default/share/spectec-target-p4/specs`.
`check_spec_provenance.py` compared its 103 `.spectec` files with both the
frozen `sweeps/remeasure-69145b19/spec-69145b19/` snapshot and the 103
measured SHA-256 values in the audit's `provenance-check.json`: identical file
sets and bytes, zero mismatches (`spec-provenance.json`).

Run `python3 paper/evidence/2026-12-14-source-termination-audit/runtime/whole-program/run_cases.py`
from the repository root. Each subprocess has a 15-second bound. Exact commands,
exit codes, first error locations, and output tails are in `results.json`; full
stdout and stderr are in the adjacent per-case files.

| Program | SL typecheck | SL instantiate | Meaning |
| --- | --- | --- | --- |
| `acyclic-control.p4` | success, exit 0 | success, exit 0 | CLI and package wrapper control |
| `self-control.p4` | `ConstructorType_ok` failure, exit 1 | same failure, exit 1 | local `C() child` cannot refer to its enclosing constructor during typechecking |
| `acyclic-switch-control.p4` | success, exit 0 | not run | switch syntax control |
| `self-switch-control.p4` | `ConstructorType_ok` failure, exit 1 | not run | `C.apply()` inside a switch case is rejected during typechecking |

The default IL typechecker also accepts `acyclic-control.p4` and rejects
`self-control.p4` (`Program_ok` fails). No case timed out. Thus these surface
programs provide **typing rejection**, not an executed nontermination trace.

The source ordering explains the result. `Decl_ok/controlDeclaration` checks
`ControlLocalDeclList_ok` and its apply body before adding the constructor to
the typing context (`spectec/specs/p4/5-typing/5.11-typing-declaration.spectec`,
lines 707–744). The local instantiation and direct application therefore
cannot resolve `C()` while `C` itself is being checked. `Program_inst` requires
`Program_ok` before instantiating declarations
(`spectec/specs/p4/7-instantiation/7.07-inst-declaration.spectec`, lines
621–628). This does not invalidate the raw relation witnesses, which supply a
finite `GLOBAL.CONSTRUCTOR` environment directly, outside `Program_ok`.
