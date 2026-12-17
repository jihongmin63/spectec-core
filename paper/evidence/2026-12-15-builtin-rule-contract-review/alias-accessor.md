# Required callback dependency: record alias access and update

While testing the actual eBPF `verify` callback, `$find_var_e` reached
`field_localEvalLayer_FRAMES` with a `struct_localInstLayer` value and stayed
irreducible. The declaration is `syntax localEvalLayer = localInstLayer`.
The translator emitted access/update rules only for the underlying record name,
while expressions retained the alias name. Global/block layer aliases have the
same issue.

The new `To_ctrs.struct_alias_defs` contributes alias access/update forwarders
to the ordinary prunable rule pool. They resolve alias chains to the underlying
record operations. Constructors, value equality, specification inputs, and
exclusion policy are unchanged. The independent tiny fixture checks both reads
and updates through a two-level alias in actual Native Maude execution.

`alias-accessor-red.log` records the pre-fix failure:
`field-chained-FIELD(struct-base(nat(3)))` instead of `nat(3)`.
`alias-accessor-green.log` records both checks passing after the fix.
This is an additional translator repair required by the requested callback
semantics; all 868 inputs must be regenerated to measure its full impact.

Extern evaluation relations remain excluded by the frozen reporting scope.
The old dependency audit counts zero in-scope callers for the two extern
callback builtins and init_archState, and 34 for init_objectState. Completing
all 15 builtin declarations does not add the excluded relations to the study.
