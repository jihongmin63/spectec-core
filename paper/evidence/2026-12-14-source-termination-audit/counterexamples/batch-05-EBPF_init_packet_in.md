# `EBPF_init_packet_in`: finite context with an infinite constructor call

## Finite input

All brackets below use the source SpecTec constructors. `eps` is an empty list, `_EMPTY` is an empty annotation list, and `{ eps }` denotes an empty map. Let:

```text
D = _EMPTY BOOL (_BARE "packet_in" `< eps `>) `( eps `) "again" eps ';'
B = _EMPTY `{ eps `}                    // empty blockStatementIR
C = CONTROL `< eps `> `( eps `) `( eps `) `{ [D] APPLY B `}
G = { CONSTRUCTOR `{ ("packet_in" `( eps `) ':' C) `},
      TYPE `{ eps `}, CALLABLE `{ eps `}, FRAME `{ eps `} }
K = { TYPE `{ eps `}, CALLABLE `{ eps `}, STATE `{ eps `}, FRAME `{ eps `} }
L = { TYPE `{ eps `}, FRAMES ([ `{ eps `} ]) }
EC0 = { GLOBAL G, BLOCK K, LOCAL L }
ARCH0 = { STATE $init_archState, STORE `{ eps `} }
S0 = $init_objectState("packet_in", eps, eps, eps) : objectState

EBPF_init_packet_in: EC0 ARCH0 |- S0 : ? ?
```

Here `[D]` is the one-element `controlLocalDeclarationIR*` list (`D :: eps`); it is finite and shared by lookup, not expanded into an infinite syntax tree. `D` is an `instantiationIR`: `BOOL` is a `typeIR`, its constructor target is `_BARE "packet_in" `< eps `>`, its argument list and optional initializer are empty, and its name is `"again"`. `C` is a `controlObjectConstructorDef` with empty type, apply, and constructor parameter lists. The only constructor-map key has the nullary `callableId` shape selected by `$callTargetKey("packet_in", eps)`. `S0` and `ARCH0.STATE` are opaque built-in state values; no step in the loop inspects them.

The global type-definition map is empty, so `Constructor_inst/non-aliased-none-type` applies. The sole constructor has no parameters or arguments; overload matching gives empty default and optional ID lists, alignment yields all empty lists, and both copy-in relations take their nil rules.

## Repeating path, unrolled twice

1. `EBPF_init_packet_in` starts with `Extern_init: EC0 ARCH0 |- "packet_in" "packet_in"`. Its rule calls `Constructor_inst` on `_BARE "packet_in"` with empty type and value arguments. This returns `C` by the single global constructor-map entry. `Extern_init` then calls `Constructor_call` on `C`.
2. `Constructor_call/controlConstructorDef` inherits the same `GLOBAL.CONSTRUCTOR` map. Its `ControlLocalDecls_inst` premise scans `[D]` and calls `ControlLocalDecl_inst/instantiationIR` on `D`.
3. That rule calls `InstDecl_inst/non-extern`. Its first constructor lookup again returns `C`; after extending the finite path with `"again"`, it calls `Constructor_call/controlConstructorDef` on `C`, with the same global constructor map and empty arguments.
4. The second call repeats step 2 on the same one-element local declaration list, then step 3. After depth `k`, the path has `k` additional `"again"` components, but the selected constructor and its local declaration remain `C` and `[D]`. Thus there is a valid next recursive call for every `k`; no call reaches `Block_inst`, returns an object, or updates the store.

The rule's later `EXTERN ... = externObject_packet_in` check is after `Extern_init` returns, so it cannot reject this input before the infinite path. Similarly, `InstDecl_inst/non-extern` checks that the constructed object is non-extern only *after* its recursive `Constructor_call` returns. The word “extern” in the `Extern_init` relation name does not constrain the selected constructor variant.

## Source edges

- [EBPF initial premise and later object check](../../../sweeps/remeasure-69145b19/spec-69145b19/9-arch/9.B-ebpf.spectec#L28)
- [Extern_init constructor selection and call](../../../sweeps/remeasure-69145b19/spec-69145b19/9-arch/9.0-eval-arch.spectec#L35)
- [Global constructor lookup](../../../sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.02-inst-context.spectec#L297)
- [Control constructor local-instantiation premise](../../../sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.11.2-inst-constructor-call.spectec#L198)
- [Local declaration list and instantiation dispatch](../../../sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.10.2-inst-control-declaration.spectec#L109)
- [Instantiation's recursive constructor call](../../../sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.07-inst-declaration.spectec#L140)
