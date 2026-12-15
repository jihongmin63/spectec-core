# Cross-batch dependency review

## TRUE verdict requiring downgrade

**`EBPF_init_packet_in`: TRUE → FALSE.** Its sole rule calls `Extern_init` before any object-shape check (`sweeps/remeasure-69145b19/spec-69145b19/9-arch/9.B-ebpf.spectec:28-39`). `Extern_init` resolves the name through `Constructor_inst` and calls the returned `constructorDef` without requiring it to be an extern constructor (`9-arch/9.0-eval-arch.spectec:35-50`). A finite input to `EBPF_init_packet_in` is:

- `EC.GLOBAL.TYPE` empty; `EC.GLOBAL.CONSTRUCTOR` binds the nullary target `packet_in()` to `CONTROL <eps> (eps) (eps) { [instantiationIR] APPLY {eps} }`, with the other finite context maps empty.
- `instantiationIR = _EMPTY VOID (_BARE packet_in <eps>) (eps) child eps ';'`. `VOID` fills the unused type field. `ARCH.STORE` is empty; `objectState_packet_in` is any finite object state.

This is the batch-11 self-instantiating control input with the constructor renamed `packet_in`; its exact IR construction and repeated path are in `paper/evidence/2026-12-14-source-termination-audit/counterexamples/batch-11-recursive-constructor.md`. The path is `EBPF_init_packet_in → Extern_init → Constructor_inst → Constructor_call/controlConstructorDef → ControlLocalDecls_inst → ControlLocalDecl_inst → InstDecl_inst → Constructor_inst → Constructor_call/controlConstructorDef → …`. The relevant source steps are `7-instantiation/7.11.2-inst-constructor-call.spectec:198-231`, `7-instantiation/7.10.2-inst-control-declaration.spectec:17-22,122-131`, and `7-instantiation/7.07-inst-declaration.spectec:140-153`. The global constructor binding survives `$inherit_i`, while only the path grows. The later extern-object pattern in `EBPF_init_packet_in` is never reached. This counterexample uses the declared relation-input grammar; a stronger architecture typing invariant would need to be stated explicitly to exclude it.

## Extern-default witness correction

The existing `Extern_init: FALSE` row's **particular default-parameter witness is blocked**. `Extern_init` requires `Constructor_inst` to return `('#' eps '#' eps)` (`9-arch/9.0-eval-arch.spectec:39-45`). For the proposed zero-argument `E()` call with one omitted default parameter `p`, unnamed overload matching returns `MATCH [p] eps` (`4-p4-ir/4.2-ir-call-overload.spectec:140-155,335-345`), so that premise cannot match. The witness in `counterexamples/batch-07-Extern_init.md` should not be used to justify this row or propagated to a wrapper. `Extern_init: FALSE` itself still has the finite control-constructor witness above, with its first name changed from `packet_in` to `E`.

## Other checked TRUE boundaries

No further TRUE downgrade was found along these constructor/extern dependencies. `Constructor_inst` only performs finite lookup, overload matching and alias resolution (`7-instantiation/7.11.1-inst-constructor.spectec:6-37`); it does not call a constructor body. `TableAction_inst`, `TableActions_inst`, and `$init_table*` inspect or transform table syntax without calling `Expr_inst`; the `TableProperty_inst` and `TableProperties_inst` routes that do call `Expr_inst` are already FALSE. `ConstDecl_inst`, `ActionDecl_inst`, `FuncDecl_inst`, `ExternMethod_inst`, and `ExternMethods_inst` only bind definitions. The instantiation relation/list wrappers that reach `Constructor_call` or `Expr_inst` are already FALSE in the 856-row TSV.

This finding assumes finite, acyclic syntax, contexts, maps, stores and numeric repeat counts. Finite input size does not bound constructor-call depth. Claims about helpers such as `$repeat_`, finite-map operations and `$cast_int` also require their opaque built-in implementations to terminate on supported values; source clauses alone do not prove that property. `Var_init` and `EBPF_init_globals` remain conditional on that built-in assumption and on concrete types accepted by `$default` (`3-operations/3-operations.spectec:999-1041`).
