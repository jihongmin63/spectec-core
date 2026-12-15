# Why sort remains unresolved

The claim is limited to this audited repository and source snapshot. `$sort_` is declared in `spectec/specs/p4/0-aux/0.0-stdlib.spectec:210`. The original IL and SL generic builtin probes both report that it is declared but not implemented. `spectec/targets/p4/builtins/builtins_p4.ml:5` collects the target registry; `lists.ml:58` registers rev_, concat_, distinct_, partition_, and assoc_, but no sort_.

Local commit c67b608887c69033a091e2385da1964e2f230157 imported a new upstream concrete specification. Its old path `spectec/examples/p4-concrete/0-aux/0.0-stdlib.spectec:215` already declares sort_. The commit describes copying spec files from upstream revision 89a52b51fb24, not importing all runtime builtin implementations. Commit 89eeb17c2bcb831109fd034346a2ad7a0f431c15 later fills numeric builtin gaps but does not add sorting. This establishes a spec/implementation gap in the audited target; the reviewed history does not explain why sorting was omitted. It does not establish that upstream lacks sorting. A web attempt to inspect the referenced upstream builtin directory failed, so no upstream implementation claim is made.

The select_action source comments require ascending priority but do not specify equal-key order. No guessed stable-sort implementation was added, and the source snapshot remains untouched.
