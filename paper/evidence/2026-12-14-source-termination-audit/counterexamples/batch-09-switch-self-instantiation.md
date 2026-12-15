# Self-instantiating control in switch-case instantiation

Input to `SwitchCase_inst` (or singleton `SwitchCases_inst`) is a finite IR case and an ordinary finite context/store. Let the context's global constructor environment contain the nullary constructor `C()` mapped to the finite control constructor definition

```
CONTROL <eps> (eps) (eps) {
  eps
  APPLY { SWITCH (D 0 # (INT CTK)) {
    DEFAULT: { _BARE C<eps>.apply(eps); }
  } }
}
```

Use an empty global type-definition environment and other environments, one empty local frame, and an empty store. The supplied case is `DEFAULT: { _BARE C<eps>.apply(eps); }`; the cursor is `LOCAL`. The direct application has empty type and value argument lists. `D 0 # (INT CTK)` is a `typedExpressionIR` as required by the switch syntax; instantiation passes it through without evaluation. The compact braces stand for blocks with empty annotation lists. All displayed syntax has finite size, and the constructor contains a name reference to `C`, not a cyclic AST node.

Bounded reproduction of the repeating proof obligation:

1. `SwitchCase_inst/blockStatementIR` on `DEFAULT: { _BARE C<eps>.apply(eps); }` invokes `Stmt_inst` on the block (`7.06-inst-statement.spectec` lines 191-195).
2. `Block_inst` visits its sole block element and `BlockElementStmt_inst/statementIR` invokes `Stmt_inst` on `_BARE C<eps>.apply(eps);` (lines 255-259, 288-293).
3. `Stmt_inst/directApplicationStatementIR` invokes `DirectApplicationStmt_inst` (lines 58-65), which finds `C()` in the finite global constructor map and invokes `Constructor_call` (lines 26-40). The `Constructor_inst/non-aliased-none-type` lookup is enabled by the empty type-definition environment (`7.11.1-inst-constructor.spectec` lines 6-13).
4. `Constructor_call/controlConstructorDef` invokes `Block_inst` on the control's `APPLY` body (`7.11.2-inst-constructor-call.spectec` lines 198-235). That block visits the switch statement; `Stmt_inst/switchStatementIR` invokes `SwitchCases_inst` on its singleton case (lines 225-230). The `cons` rule invokes `SwitchCase_inst` on the identical case (lines 216-222).
5. Repeat steps 1-4. The context's `GLOBAL.CONSTRUCTOR` still contains `C()` because `$inherit_i(GLOBAL, IC)` resets block/local layers only (`7.02-inst-context.spectec` lines 97-108). The path grows by one `C` on each entry, while the store remains unchanged before the next nested call; no premise tests path length or forces progress in the case syntax. This reproduces at least three nested `SwitchCase_inst` calls and extends without bound.

The same path starts directly from `SwitchCases_inst` on the singleton case. The recursion is through constructor instantiation and a control body, not through the syntactic tail of the input case list. This is a source-rule infinite premise unfolding on admissible finite relation inputs; no interpreter run was performed. It does not assert that a complete surface P4 program passes separate typing or declaration checks. It is a counterexample to termination of both assigned relations.
