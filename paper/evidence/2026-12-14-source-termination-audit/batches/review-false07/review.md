# Independent review: `Extern_init` (corrected)

**Verdict: UPHOLD FALSE for finite, grammar-shaped relation inputs, but REJECT the submitted default-parameter witness.** This is a bounded symbolic rule review, not an executed SpecTec test or a well-typed source-program example.

## Why the submitted witness fails

`Extern_init` requires `Constructor_inst` to return **both** `id_default* = eps` and `id_optional* = eps`, then passes those empty lists to `Constructor_call` (`9-arch/9.0-eval-arch.spectec:35-47`). A one-parameter `E(p = E())` called as `E()` matches the unnamed overload rule with `id_default* = [p]` (`4-p4-ir/4.2-ir-call-overload.spectec:133-155,335-345`). Thus its `Constructor_inst` result cannot satisfy the `Extern_init` premise. The original `Copy_in_inst_default` cycle is real for a direct constructor call with `[p]`, but **does not start from `Extern_init`**. My previous review missed this equality constraint.

## Replacement relation-input witness

Take a finite `EC` whose global constructor map has one entry keyed `C()` and bound to the nullary control constructor below. Use finite empty frames and store; choose `nameIR_extern = C` in `Extern_init`.

```text
constructorDef_C = CONTROL <eps> (eps) (eps)
  { [ _EMPTY VOID (_BARE C <eps>) (eps) child eps ';' ]
    APPLY _EMPTY { eps } }
```

The `VOID` field fills the `typeIR` slot of `instantiationIR` (`4-p4-ir/4.0-ir-syntax.spectec:538-543`); it is not inspected before the repeating call. `instantiationIR` is an allowed control local declaration (`4-p4-ir/4.0-ir-syntax.spectec:851-861`). The control constructor form is `7-instantiation/7.11.2-inst-constructor-call.spectec:191-205`. The map value is a finite syntax tree; it does not contain a cyclic pointer.

1. `globalEvalLayer` is `globalInstLayer`, including the constructor map (`8-dynamic/8.01.1-eval-context.spectec:7,21-24`; `7-instantiation/7.02-inst-context.spectec:7-11`). `Extern_init` copies it into `IC` (`9-arch/9.0-eval-arch.spectec:35-40`).
2. `Constructor_inst` uses the global map (`7-instantiation/7.11.1-inst-constructor.spectec:6-23`; `7-instantiation/7.02-inst-context.spectec:291-308`). The getter explicitly accepts a `CONTROL` constructor and returns its empty constructor-parameter list (`6-dynamic-runtime/6.3.2-constructor-def-aux.spectec:16-18`). The zero-argument overload clause returns `eps` for defaults and optionals (`4-p4-ir/4.2-ir-call-overload.spectec:118-131,335-345`). Therefore the *exact* `'#' eps '#' eps` premise of `Extern_init` succeeds. Its rule has no guard requiring `constructorDef` to be `EXTERN` (`9-arch/9.0-eval-arch.spectec:41-47`).
3. `Constructor_call/controlConstructorDef` inherits the same global map, aligns the empty constructor parameters, takes the empty copy-in base cases, and reaches its local declarations (`7-instantiation/7.11.2-inst-constructor-call.spectec:198-231`; `7-instantiation/7.02-inst-context.spectec:94-108`; `7-instantiation/7.11.2-inst-constructor-call.spectec:16-19,56-59`).
4. The singleton local declaration takes `ControlLocalDecls_inst/cons-some` and `ControlLocalDecl_inst/instantiationIR` (`7-instantiation/7.10.2-inst-control-declaration.spectec:17-22,122-131`). `InstDecl_inst/non-extern` resolves `C()` and calls `Constructor_call` again *before* its later non-extern object check or store write (`7-instantiation/7.07-inst-declaration.spectec:140-159`). The same nullary constructor and empty lists recur. Only `IC.PATH` gains another `child`; the global map survives and no premise bounds path length (`7-instantiation/7.02-inst-context.spectec:85-108`).

This replacement depends on an **untyped relation input** that binds a control constructor under the name supplied to a relation labeled `Extern_init`. The source rule does not impose constructor-kind consistency, but the example is not evidence of a well-typed extern initialization. `Program_inst` first invokes `Program_ok` (`7-instantiation/7.07-inst-declaration.spectec:621-628`); whole-program reachability is a separate claim.

## `EBPF_init_packet_in`

For its declared arbitrary `evalContext` and `arch` inputs, set the same nullary control constructor map key to `packet_in()` and invoke the rule. Its **first** premise is `Extern_init(EC, ARCH, "packet_in", "packet_in")` (`9-arch/9.B-ebpf.spectec:24-31`), so a sequential rule evaluator enters the same unbounded path. The later premise requires the returned object to have `EXTERN` shape (`9-arch/9.B-ebpf.spectec:32-41`); it would reject a *completed* control object, but is never reached on this path. Hence the replacement supports **FALSE for operational termination of `EBPF_init_packet_in` on declared relation inputs**. It does not prove divergence for well-typed eBPF programs or for inputs prevalidated to contain an extern `packet_in` constructor. Under a purely declarative big-step interpretation, the witness establishes no finite result; it should not be described as an executed trace.
