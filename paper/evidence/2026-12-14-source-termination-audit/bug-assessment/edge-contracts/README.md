# Constructor-kind edge contracts

## Assessment

No unintended nontermination of a normally type-checked P4 program is established here. The existing 34 FALSE findings concern raw, well-shaped SpecTec relation inputs. This probe confirms a narrower contract gap: `Extern_init` accepts a normally terminating `CONTROL` constructor and stores its control object even though its prose says it initializes an extern. Whether that counts as a language implementation bug depends on whether `Extern_init` is promised to reject arbitrary raw `evalContext` inputs or may rely on its caller's typed-program invariant. The latter invariant has not been disproved here.

The eBPF caller does reject the normally terminating wrong object kind, but only **after** `Extern_init` returns. Thus the check cannot prevent a raw recursive control constructor from diverging inside `Extern_init`. This is a real source-level order-of-premises fact and a raw-relation nontermination witness; it is not yet a demonstrated error on a surface P4 program.

## Finite probes

[`witnesses.spectec`](witnesses.spectec) appends three nullary `Audit_run_*` wrappers to the unchanged 103-file source specification. Each uses one finite, empty-body `CONTROL` constructor under the `packet_in()` key, an empty store, and a finite evaluation context. The shared executable is `runtime/harness/run.exe`; it invokes the original `Interp.eval_rel` with the original P4 builtins and state policy. All three runs used IL mode and a constructor-entry bound of 16. The bound was never reached.

| Wrapper / log | Observed result | Meaning |
| --- | --- | --- |
| [`Extern_init-IL.log`](Extern_init-IL.log) | `Extern_init` exits successfully; wrapper `RESULT RETURNED`; one `Constructor_call/controlConstructorDef` entry and exit; 9 relation-input checks | Raw `Extern_init` does not reject a control object. |
| [`EBPF_init_packet_in-IL.log`](EBPF_init_packet_in-IL.log) | `Extern_init` exits successfully, then `EBPF_init_packet_in` exits false; wrapper `RESULT EVALUATION_ERROR`; one constructor entry and exit; 10 checks | The diagnostic identifies `9.B-ebpf.spectec:35`, `condition object <: externObject was not met`. The architecture rule rejects the normal mismatch after instantiation. |
| [`InstDecl_inst-IL.log`](InstDecl_inst-IL.log) | `InstDecl_inst/extern` first calls a successful control constructor, then its object-kind pattern fails; `InstDecl_inst/non-extern` is tried and the relation returns successfully. Two `Constructor_call` entries and exits, 11 checks; the second call uses the interpreter cache. | On a finite control object, the late extern test causes an extra relation invocation but does not make the declaration fail. For a self-instantiating raw constructor, the first branch cannot return to that test or to the non-extern fallback. |

The harness process itself exits 0 for `RESULT EVALUATION_ERROR` because it records evaluator failure as a result rather than a process error. The result and `Rel_exit` flags above are the relevant observations.

These probes can be reproduced from the repository root by invoking `paper/evidence/2026-12-14-source-termination-audit/runtime/harness/run.exe` with arguments `sweeps/remeasure-69145b19/spec-69145b19`, this `witnesses.spectec`, the wrapper `Audit_run_Extern_init` (or `Audit_run_EBPF_init_packet_in`, `Audit_run_InstDecl_inst`), the corresponding relation name, `IL`, and `16`.

## Source contract and whole-program boundary

[`9.0-eval-arch.spectec`](../../../../../sweeps/remeasure-69145b19/spec-69145b19/9-arch/9.0-eval-arch.spectec#L28) describes `Extern_init` as extern initialization. Its sole rule resolves a nullary constructor, calls `Constructor_call`, and stores the returned object without an `EXTERN` pattern check (lines 35–51). [`9.B-ebpf.spectec`](../../../../../sweeps/remeasure-69145b19/spec-69145b19/9-arch/9.B-ebpf.spectec#L28) calls it for `packet_in`, then matches the stored object as `EXTERN` at lines 35–37. [`7.07-inst-declaration.spectec`](../../../../../sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.07-inst-declaration.spectec#L100) similarly puts `Constructor_call` before the object-kind check in both `InstDecl_inst` branches (extern at lines 100–116, non-extern at 140–156). A recursive call can therefore block both checks.

The full-program route has a separate gate: `Program_inst` invokes `Program_ok` before instantiating declarations (`7.07-inst-declaration.spectec`, lines 621–628). The existing [`whole-program/README.md`](../../runtime/whole-program/README.md) records that a surface `control C() { C() child; ... }` is rejected by both IL and SL typing, and a self-application variant is rejected by SL typing (IL was not tested for that variant). `Decl_ok/controlDeclaration` checks local declarations and the body before adding `C` to its constructor context. A successful ordinary self-instantiating P4 program has not been produced. The raw `evalContext` in this probe is supplied directly to a relation and was not obtained from `Program_ok`; its kind mismatch therefore does not establish an error in the typed whole-program pipeline.

Further claims would require a type-checked surface program whose `Program_init` result puts a non-extern constructor under the architecture's `packet_in` key, or a documented public contract saying `Extern_init` must reject any such raw context before executing its constructor. Neither is established by this probe. No specification, interpreter, or original audit result was changed.
