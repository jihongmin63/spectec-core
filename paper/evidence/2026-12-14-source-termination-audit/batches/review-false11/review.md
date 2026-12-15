# Independent review: batch 11 FALSE rows

**Result:** uphold all 28 proposed FALSE classifications for the **declared relation inputs**. This is a source-rule, symbolic unbounded-path review, not an executed SpecTec reproduction or a claim that the witness passes whole-program P4 typing.

## Common finite witness and premises

Use a finite `instContext` with empty block/local layers, empty store, empty global type map, and a **single global constructor-map entry keyed by callable ID `C()`**. Its value is the finite control constructor `CONTROL <eps> (eps) (eps) { [D] APPLY (_EMPTY {eps}) }`, where `D = _EMPTY VOID (_BARE C <eps>) (eps) child eps ';'`. The global type-map miss selects `Constructor_inst/non-aliased-none-type`; the singleton `C()` overload matches zero constructor parameters and zero arguments. All empty type/argument/default/optional lists align and copy in through their empty cases. The `VOID` field in `D` is syntactically a `typeIR` and is not inspected before the recursive call. Sources: `7.02-inst-context.spectec:31-35,97-108,283-308`; `7.11.1-inst-constructor.spectec:6-13`; `4.2-ir-call-overload.spectec:118-131,267-280,335-345`; `4.1-ir-call-helper.spectec:66-84`; `4.0-ir-syntax.spectec:538-543`; `6.3.1-constructor-def.spectec:17-32`.

The repeating path is `Constructor_call/controlConstructorDef` → `ControlLocalDecls_inst/cons-some` → `ControlLocalDecl_inst/instantiationIR` → `InstDecl_inst/non-extern` → `Constructor_inst(C())` → `Constructor_call/controlConstructorDef`. The callee uses `$inherit_i(GLOBAL, IC)`, which resets block/local layers but preserves `GLOBAL.CONSTRUCTOR` and `PATH`; `InstDecl_inst` extends the path with `child` before the next call. No finite list is depleted across the cycle. Sources: `7.11.2-inst-constructor-call.spectec:198-231`; `7.10.2-inst-control-declaration.spectec:17-22,122-131`; `7.07-inst-declaration.spectec:140-164`; `7.02-inst-context.spectec:85-108`. The [shared witness](../../counterexamples/batch-11-recursive-constructor.md) describes this path, but its prose should specify the `C()` callable key and empty global type map as above.

Here `E` means the typed constructor-call expression `((_BARE C <eps>)(eps)) # (VOID CTK)`; `A` means the direct application statement `(_BARE C <eps>).APPLY(eps);`; `D` is the local instantiation above. Empty annotations and an empty store suffice. Each row names a finite **direct input** to that relation; all other relation inputs are the finite common context, store, and applicable cursor.

| Symbol | Decision | Direct input and route | Measured source anchor |
|---|---|---|---|
| `Expr_inst` | Uphold | `E`; constructor-expression branch calls `Constructor_call(C)`. | `7.04-inst-expression.spectec:283-295` |
| `Exprs_inst` | Uphold | `[E]`; head evaluation enters `Expr_inst` before tail. | `7.04-inst-expression.spectec:365-369` |
| `Argument_inst` | Uphold | Argument `E` (also `x=E`); delegates to `Expr_inst`. | `7.05-inst-argument.spectec:8-14` |
| `DirectApplicationStmt_inst` | Uphold | `A`; `Constructor_inst` is called on **empty constructor arguments**, then `Constructor_call(C)`. The `apply` argument list is separate; choose it empty. | `7.06-inst-statement.spectec:26-40` |
| `Stmt_inst` | Uphold | Statement `A`; direct-application branch. | `7.06-inst-statement.spectec:58-65` |
| `BlockElementStmt_inst` | Uphold | Statement element `A`; delegates to `Stmt_inst(LOCAL,…)`. | `7.06-inst-statement.spectec:255-259` |
| `BlockElementStmtList_inst` | Uphold | `[A]`; head enters previous route before tail. | `7.06-inst-statement.spectec:270-279` |
| `Block_inst` | Uphold | Empty-annotation block `{[A]}`; delegates to element list. | `7.06-inst-statement.spectec:288-293` |
| `ParserStmt_inst` | Uphold | Parser statement `A`; direct-application branch uses `LOCAL` cursor. | `7.09.1-inst-parser-statement.spectec:38-45` |
| `ParserBlockElementStmt_inst` | Uphold | Parser statement element `A`; delegates to `ParserStmt_inst`. | `7.09.1-inst-parser-statement.spectec:109-113` |
| `ParserBlockElementStmtList_inst` | Uphold | `[A]`; head enters previous route. | `7.09.1-inst-parser-statement.spectec:124-133` |
| `ParserBlock_inst` | Uphold | Empty-annotation parser block `{[A]}`; delegates to element list. | `7.09.1-inst-parser-statement.spectec:143-148` |
| `ParserState_inst` | Uphold | A finite state with statement list `[A]` and any syntactically valid transition; enters list before state binding. | `7.09.2-inst-parser-state.spectec:9-26` |
| `ParserStates_inst` | Uphold | Singleton list of that state; head enters `ParserState_inst`. | `7.09.2-inst-parser-state.spectec:38-44` |
| `ParserLocalDecl_inst` | Uphold | Local declaration `D`; instantiation alternative calls `InstDecl_inst(BLOCK,…)`. | `7.09.3-parser-declaration.spectec:17-22` |
| `ParserLocalDecls_inst` | Uphold | `[D]`; head enters previous route. | `7.09.3-parser-declaration.spectec:65-74` |
| `TableProperty_inst` | Uphold | `CUSTOM q = E;`; `Expr_inst(LOCAL,…)` is a premise before property replacement. | `7.10.1-inst-control-table.spectec:123-134` |
| `TableProperties_inst` | Uphold | Singleton list of that custom property; head enters previous route. | `7.10.1-inst-control-table.spectec:153-159` |
| `ControlLocalDecl_inst` | Uphold | `D`; instantiation alternative calls `InstDecl_inst(BLOCK,…)`. | `7.10.2-inst-control-declaration.spectec:17-22` |
| `ControlLocalDecls_inst` | Uphold | `[D]`; `cons-some` evaluates the head before its tail. | `7.10.2-inst-control-declaration.spectec:122-131` |
| `InstDecl_inst` | Uphold | `D`; non-extern branch resolves `C()` and calls it. | `7.07-inst-declaration.spectec:140-164` |
| `Decl_inst` | Uphold | Global declaration `D`; instantiation branch calls `InstDecl_inst(GLOBAL,…)`. | `7.07-inst-declaration.spectec:167-172` |
| `Decls_inst` | Uphold | `[D]`; head calls `Decl_inst` before list tail. | `7.07-inst-declaration.spectec:610-614` |
| `Copy_in_arg_inst` | Uphold | Caller argument `E`, arbitrary fresh callee ID; evaluates through `Argument_inst` before callee binding. | `7.11.2-inst-constructor-call.spectec:5-13` |
| `Copy_in_inst` | Uphold | One caller argument `[E]` and one callee ID; cons enters `Copy_in_arg_inst`. | `7.11.2-inst-constructor-call.spectec:21-32` |
| `Copy_in_arg_inst_default` | Uphold | A finite `parameterIR` with default initializer `= E`; evaluates `Expr_inst` before callee binding. | `7.11.2-inst-constructor-call.spectec:36-45`; `2.3.1-type-callable.spectec:11-21` |
| `Copy_in_inst_default` | Uphold | Singleton list of that defaulted parameter; cons enters previous route. | `7.11.2-inst-constructor-call.spectec:61-72` |
| `Constructor_call` | Uphold | Direct control-constructor input above with empty type/argument/default/optional lists; local declaration list restarts at each depth. | `7.11.2-inst-constructor-call.spectec:198-231` |

**Scope limit:** these are admissible inputs to the individual relations, whose declarations accept IR terms and finite contexts (`7.03-inst-relation.spectec:5-13,23-75,95-160,186-213,231-336`). This review did not run an interpreter or prover on the recursive input, so the evidence is an explicit symbolic infinite path in the measured source rules, not a runtime timeout or executed reproduction. No active rerun was touched.
