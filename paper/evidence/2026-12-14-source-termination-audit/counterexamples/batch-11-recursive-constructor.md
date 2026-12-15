# Batch 11: recursive constructor context

## Admissible relation input

Let `IC` be the finite `$empty_instContext` with one change: `GLOBAL.CONSTRUCTOR` is the singleton map `{ C() : constructorDef_C }`, keyed by callable ID `C()` and with no other constructor entries. In particular, `GLOBAL.TYPE` is empty; the other global, block, and local maps and frames have their empty-context values, and `PATH` starts empty. Let `STO` be `$empty_store`. Use the cursor required by the starting relation. The fully shaped finite control constructor and its one local instantiation are:

```text
constructorDef_C = CONTROL < eps > ( eps ) ( eps )
  { [ D ] APPLY controlBodyIR_empty }
D = _EMPTY VOID (_BARE C < eps >) ( eps ) child eps ';'
controlBodyIR_empty = _EMPTY { eps }
```

Here `VOID` is a concrete `typeIR` filler; `InstDecl_inst` does not inspect that field before the repeating call. `D` has empty annotations, initializer, type arguments, and constructor arguments. Because `GLOBAL.TYPE` is empty, `Constructor_inst/non-aliased-none-type` selects the global `C()` constructor entry; the zero parameter overload matches the zero argument call. Empty alignment and copy-in premises use their base cases. The `child` name is nested at each level because `InstDecl_inst` extends `PATH` before calling the constructor again. No finite list is depleted across that cycle. The relation input is finite and matches the input categories; this witness does not depend on an infinite syntax tree.

## Bounded repeating prefix

1. `Constructor_call(C)` takes the control branch at `7.11.2-inst-constructor-call.spectec:198` and inherits the global map at line 208.
2. Its local declaration list at lines 228-231 selects its first `instantiationIR` via `ControlLocalDecls_inst` at `7.10.2-inst-control-declaration.spectec:122-131`, then `ControlLocalDecl_inst` at lines 17-22.
3. `InstDecl_inst` at `7.07-inst-declaration.spectec:140-153` resolves `C()` with `Constructor_inst` and invokes `Constructor_call(C)` again. The argument and parameter lists remain empty; `PATH` gains one `child`, while the global constructor entry remains available.
4. Repeat steps 1-3 for `child.child` and `child.child.child`. The same source rule sequence remains enabled at every depth.

Thus the source rules admit an unbounded symbolic path. This is a bounded unfolding of rule premises, not an executed SpecTec trace or a tool timeout. A standalone `Expr_inst` input `E = ((_BARE C <eps>)(eps)) # (VOID CTK)` reaches the same cycle through `7.04-inst-expression.spectec:283-295`. A direct application input `A = (_BARE C <eps>).APPLY(eps);` reaches it through `7.06-inst-statement.spectec:26-40`; the constructor arguments are empty, separately from the empty `apply` arguments. A custom table property initialized by `E` reaches it through `7.10.1-inst-control-table.spectec:127-134`. The list and wrapper relations in this batch reach these seeds by taking a singleton list or the relevant constructor alternative. For copy-in witnesses, use one argument or default initializer equal to `E`; `7.11.2-inst-constructor-call.spectec:5-13,36-45` evaluates it.

The witness is at the relation-input level. A separate, whole-program typing restriction could exclude it from a well-typed P4 program, but the source rules audited here impose no such restriction on these relation inputs.
