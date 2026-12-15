# Extern_init: self-instantiating nullary CONTROL constructor

This is a bounded symbolic derivation over a raw `Extern_init` relation input. It is not an executed SpecTec test, and it does not assert that a separately type-checked whole P4 program would admit the same declaration.

## Finite input

Use the single nameIR `"E"` for the requested constructor and for the recursive constructor target. Let `D_E` and `I_E` be these finite IR terms:

```text
D_E = CONTROL < eps > ( eps ) ( eps )
        { [ I_E ] APPLY (_EMPTY { eps }) }
I_E = _EMPTY VOID (_BARE "E" < eps >)
        ( eps ) "child" eps ';'
```

`D_E` has no type parameters, apply parameters, constructor parameters, or default/optional parameters. Its only local declaration is `I_E`, an `instantiationIR` with empty annotations, a valid `VOID` typeIR field, no type or value arguments, no object initializer, and a fixed child name. `VOID` is in `typeIR` (`2-static-runtime/2.2.1-type.spectec:12,29-35,184-190`); the instantiation and control local declaration shapes are at `4-p4-ir/4.0-ir-syntax.spectec:538-543,853-867`. The empty control body is the `blockStatementIR` shape at lines 391-394.

Take the finite evaluation context and architecture state:

```text
EC = {
  GLOBAL = { CONSTRUCTOR = { ("E" (eps)) : D_E },
             TYPE = {}, CALLABLE = {}, FRAME = {} },
  BLOCK  = { TYPE = {}, CALLABLE = {}, STATE = {}, FRAME = {} },
  LOCAL  = { TYPE = {}, FRAMES = [ {} ] }
}
ARCH = { STATE = sigma, STORE = {} }
```

Here `sigma` is any finite `archState` value; it is never inspected on the repeating prefix. The map key is the nullary call target `E()`. All other maps and the store are empty. Start with the raw relation call `EC ARCH |- "E" "x" : ARCH_out`. `Extern_init` builds `IC` from these EC layers with `PATH = []` (`9-arch/9.0-eval-arch.spectec:35-40`). No cyclic value appears in EC, ARCH, `D_E`, or `I_E`; `D_E` contains a finite reference to the name `E`, which resolves through the global constructor map.

## Premises and repeating prefix

1. `Constructor_inst` looks up `_BARE "E"` with zero type and value arguments. The empty type map selects its non-aliased rule (`7-instantiation/7.11.1-inst-constructor.spectec:6-13`). The sole nullary overload has arity zero, so unnamed overload matching yields `MATCH eps eps` (`4-p4-ir/4.2-ir-call-overload.spectec:118-131`). Hence the exact required output `D_E <eps> ( '#' eps '#' eps )` matches the `Extern_init` premise at `9-arch/9.0-eval-arch.spectec:41-43`.
2. `Extern_init` invokes `Constructor_call` on `D_E` with that empty argument/default/optional triple (`9-arch/9.0-eval-arch.spectec:45-47`). The control-constructor branch matches (`7-instantiation/7.11.2-inst-constructor-call.spectec:198-205`). `$inherit_i(GLOBAL, IC)` resets block/local layers while retaining the global constructor map and path (`7-instantiation/7.02-inst-context.spectec:97-104`). Empty type, argument, and constructor-parameter lists make alignment and copy-in finite and vacuous (`7-instantiation/7.11.2-inst-constructor-call.spectec:210-227`).
3. Its singleton local declaration list enters `ControlLocalDecls_inst` (`7-instantiation/7.11.2-inst-constructor-call.spectec:228-231`; `7-instantiation/7.10.2-inst-control-declaration.spectec:122-131`). The `instantiationIR` case calls `InstDecl_inst` at cursor BLOCK (`7.10.2-inst-control-declaration.spectec:17-22`).
4. `InstDecl_inst/non-extern` resolves `I_E`'s target `_BARE "E" <eps>` with empty arguments, enters the name `"child"` into the path, and invokes `Constructor_call` on the same `D_E <eps> (eps '#' eps '#' eps)` (`7-instantiation/7.07-inst-declaration.spectec:140-154`). Its object-kind check is at line 156, after the recursive constructor call; it cannot stop the prefix.
5. Repeat steps 2-4 with paths `[]`, `["child"]`, `["child", "child"]`, and so on. At each depth the finite global map still supplies the same `D_E`, the argument/default/optional lists stay empty, and the next local declaration is the same `I_E`. No premise consumes a decreasing input or reaches the control body/object construction while this path is taken.

The repeated source-rule path is `Extern_init -> Constructor_inst -> Constructor_call/controlConstructorDef -> ControlLocalDecls_inst -> ControlLocalDecl_inst/instantiationIR -> InstDecl_inst/non-extern -> Constructor_inst -> Constructor_call/controlConstructorDef -> ...`. The first three unfoldings above constitute a bounded reproduction of an unbounded derivation, independent of any timeout.
