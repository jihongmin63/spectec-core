# Independent review of batch 10: `ObjectDecl_inst` and `ObjectDecls_inst`

**Verdict: uphold both `FALSE` verdicts for the declared instantiation relations on finite, syntax-admissible relation inputs.** This is a source-rule repeating path, not an executed interpreter trace or a demonstration that a well-typed P4 program can produce the input.

## A fully shaped relation input

The witness can use an otherwise empty `instContext` with one entry in `GLOBAL.CONSTRUCTOR`: the zero-argument callable `C()` maps to the finite control constructor

```text
CONTROL < eps > ( eps ) ( eps )
  { [ _EMPTY VOID (_BARE "C" < eps >) ( eps ) "child" eps ';' ]
    APPLY (_EMPTY { eps }) }
```

Here `VOID` fills the mandatory `typeIR` field; the local item has empty annotations, type arguments, constructor arguments, and object initializer. Start `ObjectDecl_inst` with the same instantiation IR except name `"root"`, or start `ObjectDecls_inst` with its singleton list. Use an empty store and no `GLOBAL.TYPE` entry for `C`. These are finite terms: `instantiationIR` and `objectDeclarationIR` have the shapes in measured `4-p4-ir/4.0-ir-syntax.spectec:538-549`, and an instantiation is a permitted control local declaration at `:851-867`. `VOID` is a `typeIR` via measured `2-static-runtime/2.2.1-type.spectec:12,184-190`. The absence of a type definition selects `Constructor_inst/non-aliased-none-type` at measured `7-instantiation/7.11.1-inst-constructor.spectec:6-13`; a non-typedef control type definition could instead select the `some-type` rule at `:15-23`, but is unnecessary.

## Repeating source-rule path

1. `ObjectDecl_inst/instantiationIR` delegates to `InstDecl_inst` at measured `7-instantiation/7.07-inst-declaration.spectec:72-77`. `ObjectDecls_inst/cons` first delegates to that relation at `:90-96`.
2. `InstDecl_inst/non-extern` resolves `C()` and invokes `Constructor_call` after `$enter_path_i` at measured `7-instantiation/7.07-inst-declaration.spectec:140-154`. Empty arguments match the zero-parameter overload under measured `4-p4-ir/4.2-ir-call-overload.spectec:120-131,323-345`; empty alignment and copy-in use measured `4-p4-ir/4.1-ir-call-helper.spectec:66-84` and `7-instantiation/7.11.2-inst-constructor-call.spectec:16-19,56-59`.
3. `Constructor_call/controlConstructorDef` inherits `GLOBAL`, aligns and copies the empty argument lists, then enters its one local declaration at measured `7-instantiation/7.11.2-inst-constructor-call.spectec:198-231`. `ControlLocalDecls_inst/cons-some` and `ControlLocalDecl_inst/instantiationIR` call `InstDecl_inst` on `C() child` at measured `7-instantiation/7.10.2-inst-control-declaration.spectec:17-22,122-131`.
4. The new `InstDecl_inst` resolves the same `C()` from `GLOBAL.CONSTRUCTOR` and invokes `Constructor_call` again. Measured `7-instantiation/7.02-inst-context.spectec:97-104` resets only `BLOCK` and `LOCAL`; `:243-247,297-308` show the constructor binding and lookup in `GLOBAL`. `$enter_path_i` extends `PATH` at `:85-88`, so successive finite paths are `root.child`, `root.child.child`, and so forth. No store update, local-list tail traversal, or object binding is reached before the recursive call: those occur after `Constructor_call` returns (`7.07:155-164`; `7.11.2:232-246`).

Thus every attempted derivation of this input asks for the same constructor body at a longer finite path before a result can be produced. The singleton list's decreasing tail does not matter because its head cannot finish. This supports `FALSE` as a failure of universal source termination for these raw relations. It does not claim an infinite completed output or an actually observed timeout.

## Corrections and scope

The existing batch-10 counterexample calls its local term `C<> () child;`; that is only shorthand, because measured `4.0-ir-syntax.spectec:538-541` requires a preceding `typeIR`. It also says a non-typedef type definition is produced by `Decl_inst/controlDeclarationIR`. Measured `7.07-inst-declaration.spectec:377-391` only adds the control **constructor**; a control type declaration is separately handled at `:569-578`. Neither defect blocks the corrected raw-relation witness above.

A direct, single self-instantiating control declaration is **not established as a well-typed whole-program example**. In measured `5-typing/5.11-typing-declaration.spectec:707-747`, `Decl_ok/controlDeclaration` checks local declarations at `:724-727` and only afterward adds its constructor to the typing context at `:736-747`. The local instantiation's constructor lookup occurs in its input typing context (`:96-120`). `Program_inst` first requires `Program_ok` at measured `7.07-inst-declaration.spectec:621-628`. The result here therefore must not be promoted to a `Program_inst` or well-typed-program nontermination claim without a separate reachable-input proof. The same distinction applies to the batch-11 witness's stated relation-input scope.

For batch 11, the core `Constructor_call`, `InstDecl_inst`, and `ControlLocalDecl(s)_inst` cycle is supported by the same measured rules. The listed `Expr_inst` constructor-expression path (`7-instantiation/7.04-inst-expression.spectec:283-295`), direct-application path (`7-instantiation/7.06-inst-statement.spectec:26-40`), and copy-in expression paths (`7-instantiation/7.11.2-inst-constructor-call.spectec:5-13,21-32,36-45,61-70`) also have explicit calls into that cycle for suitable raw inputs. I did not independently certify all 28 wrapper inputs or any whole-program reachability claim; each wrapper verdict needs its own branch and premise check.

No isolated, resource-bounded executable harness was established for this IR input, and no executable trace was run. The available evidence is a bounded symbolic rule prefix followed by an inductive argument that its premises repeat at every depth.

## Addendum: `Extern_init` and `EBPF_init_packet_in`

**Uphold `FALSE` for both on finite raw relation inputs, using the nullary self-instantiating control constructor.** In measured `9-arch/9.0-eval-arch.spectec:35-47`, `Extern_init` constructs an instantiation context from the evaluation context, requires `Constructor_inst` to return `('#' eps '#' eps)`, and calls the returned `constructorDef` without an extern-shape premise. Bind `E()` (or `packet_in()`) to the zero-parameter control constructor above, with its one local child instantiating the same name and no global type definition. Zero-arity matching returns empty default and optional lists (`4-p4-ir/4.2-ir-call-overload.spectec:120-131,323-345`), so the exact `('#' eps '#' eps)` premise holds. The control constructor then repeats the path already shown. The older batch-07 extern constructor with one *omitted default* parameter does **not** meet that premise: unnamed overload matching returns that parameter in the default list (`4.2-ir-call-overload.spectec:136-155`).

Measured `9-arch/9.B-ebpf.spectec:28-41` calls `Extern_init` for `"packet_in"` at line 31. Its extern-object match is at lines 35-37, after that call, so it cannot cut off the repeating constructor path. If the constructor call returned a control object, that later match would fail; it never returns in this witness. This is again a symbolic source-rule path under the declared relation inputs, not an executed trace or a well-typed architecture-program witness.
