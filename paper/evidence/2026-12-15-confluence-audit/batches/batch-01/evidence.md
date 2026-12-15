# Batch 01 source confluence evidence

Assigned representatives: 132. Each group has one member, verified against `assignment.json`. The mapped snapshot files were compared byte for byte with `spectec/specs/p4/` equivalents and all 14 match.

Scope: a TRUE below proves at most uniqueness of successful source-defined results on the stated well-sorted finite input domain, using the cited deterministic builtin contracts. It does not establish confluence of every translated CTRS term, reduction under arbitrary contexts, or CRC operational side conditions. A missing derivation is stuckness, not a second result. `otherwise` is treated as ordered fallback, as source semantics requires.

Map contract: `map<K,V>` is represented as a finite functional map at the interpreter boundary. `find_map` returns one option, `find_maps` searches frames in order, `add_map` and `update_map` replace one key, and `adds_map` folds paired lists. Raw set-of-pairs syntax with duplicate keys is outside this contract and is not conflated with accepted P4 inputs.

<a id="add-object-e"></a>

## $add_object_e

**Tool result:** YES. **Review verdict:** UNKNOWN. **Classification:** unresolved.

**Definition and overlap check:** Adding one object changes ARCH.STORE through the single $add_map call; the architecture record update has one target field and a functional-map insertion has one result.

**Dependencies/domain:** finite functional store; deterministic $add_map.

**Closed-call reduction review:** The earlier proof uses the interpreter’s functional-map contract. The declared raw source type is a set of key/value pairs (`spectec/specs/p4/0-aux/0.0-stdlib.spectec:253`), and a unique-key invariant or a closed-call joinability proof for every raw typed map was not established; this requested confluence verdict is therefore unresolved.

**Source:** spectec/specs/p4/8-dynamic/8.01.2-eval-arch.spectec:20, spectec/targets/p4/builtins/maps.ml:68.

```spectec
20: def $add_object_e(ARCH, objectId, object)
21:   = ARCH[ .STORE = STO ]
22:   -- if STO
23:       = $add_map<objectId, object>(ARCH.STORE, objectId, object)
```

<a id="add-store"></a>

## $add_store

**Tool result:** YES. **Review verdict:** UNKNOWN. **Classification:** unresolved.

**Definition and overlap check:** The only equation inserts objectId ↦ object with $add_map, so the same finite store, key and object produce the same store.

**Dependencies/domain:** finite functional store; deterministic $add_map.

**Closed-call reduction review:** The earlier proof uses the interpreter’s functional-map contract. The declared raw source type is a set of key/value pairs (`spectec/specs/p4/0-aux/0.0-stdlib.spectec:253`), and a unique-key invariant or a closed-call joinability proof for every raw typed map was not established; this requested confluence verdict is therefore unresolved.

**Source:** spectec/specs/p4/7-instantiation/7.01.2-dynamic-store.spectec:22, spectec/targets/p4/builtins/maps.ml:68.

```spectec
22: def $add_store(store, objectId, object)
23:   = store'
24:   -- if store' = $add_map<objectId, object>(store, objectId, object)
```

<a id="add-var-e"></a>

## $add_var_e

**Tool result:** MAYBE. **Review verdict:** UNKNOWN. **Classification:** unresolved.

**Definition and overlap check:** GLOBAL with qualified or bare name writes the global frame; BLOCK and LOCAL bare names select different cursors. Those four patterns do not overlap, and each selected frame receives one deterministic map insertion. LOCAL requires a nonempty frame stack.

**Dependencies/domain:** cursor constructors and prefix forms disjoint; finite functional frames; deterministic $add_map.

**Closed-call reduction review:** The earlier proof uses the interpreter’s functional-map contract. The declared raw source type is a set of key/value pairs (`spectec/specs/p4/0-aux/0.0-stdlib.spectec:253`), and a unique-key invariant or a closed-call joinability proof for every raw typed map was not established; this requested confluence verdict is therefore unresolved.

**Source:** spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:89, spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:91, spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:93, spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:95, spectec/targets/p4/builtins/maps.ml:68.

```spectec
89: def $add_var_e(GLOBAL, EC, '.' id, value) = EC[ .GLOBAL.FRAME = frame ]
90:   -- if frame = $add_map<id, value>(EC.GLOBAL.FRAME, id, value)
91: def $add_var_e(GLOBAL, EC, _BARE id, value) = EC[ .GLOBAL.FRAME = frame ]
92:   -- if frame = $add_map<id, value>(EC.GLOBAL.FRAME, id, value)
93: def $add_var_e(BLOCK, EC, _BARE id, value) = EC[ .BLOCK.FRAME = frame ]
94:   -- if frame = $add_map<id, value>(EC.BLOCK.FRAME, id, value)
95: def $add_var_e(LOCAL, EC, _BARE id, value) = EC[ .LOCAL.FRAMES = frame_h' :: frame_t* ]
96:   -- if EC.LOCAL.FRAMES = frame_h :: frame_t*
97:   -- if frame_h' = $add_map<id, value>(frame_h, id, value)
```

<a id="add-vars-e"></a>

## $add_vars_e

**Tool result:** MAYBE. **Review verdict:** UNKNOWN. **Classification:** unresolved.

**Definition and overlap check:** The empty/empty case returns EC; the paired-cons case inserts the first name/value and recurses on both tails. Their list shapes are disjoint, and induction on equal finite list length gives one context. Unequal lengths have no successful derivation.

**Dependencies/domain:** equal-length name/value lists; deterministic $add_var_e.

**Closed-call reduction review:** The earlier proof uses the interpreter’s functional-map contract. The declared raw source type is a set of key/value pairs (`spectec/specs/p4/0-aux/0.0-stdlib.spectec:253`), and a unique-key invariant or a closed-call joinability proof for every raw typed map was not established; this requested confluence verdict is therefore unresolved.

**Source:** spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:99, spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:100.

```spectec
99: def $add_vars_e(p, EC, eps, eps) = EC
100: def $add_vars_e(
101:     p, EC,
102:     prefixedNameIR_h :: prefixedNameIR_t*,
103:     value_h :: value_t*)
104:   = EC''
105:   -- if EC' = $add_var_e(p, EC, prefixedNameIR_h, value_h)
106:   -- if EC'' = $add_vars_e(p, EC', prefixedNameIR_t*, value_t*)
```

<a id="callableid"></a>

## $callableId

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The single equation uses the unique surface name and the ordered list of parameter names from $callableId'; the constructed call-target ID is fixed.

**Dependencies/domain:** deterministic $name and $callableId'; well-formed parameter list.

**Closed-call reduction review:** For a fixed closed finite prototype/parameter input, each name projection and ordered parameter-list traversal terminates; the constructor cases are disjoint. All selected right-hand sides normalize to the same call/constructor identifier or definition, joining every closed-call peak.

**Source:** spectec/specs/p4/2-static-runtime/2.0-domain.spectec:76.

```spectec
76: def $callableId(name, parameterList)
77:   = $name(name) `( $callableId'(parameterList) `)
```

<a id="callableid-of-externconstructorprototypeir"></a>

## $callableId_of_externConstructorPrototypeIR

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The constructor-prototype pattern extracts one nameIR and one parameter sequence and delegates once to $callableId_IR; no competing source clause is present.

**Dependencies/domain:** deterministic $callableId_IR; well-formed IR prototype.

**Closed-call reduction review:** For a fixed closed finite prototype/parameter input, each name projection and ordered parameter-list traversal terminates; the constructor cases are disjoint. All selected right-hand sides normalize to the same call/constructor identifier or definition, joining every closed-call peak.

**Source:** spectec/specs/p4/7-instantiation/7.07-inst-declaration.spectec:272, spectec/specs/p4/6-dynamic-runtime/6.0-domain.spectec:8, spectec/specs/p4/2-static-runtime/2.3.2-type-callable-aux.spectec:7.

```spectec
272: def $callableId_of_externConstructorPrototypeIR(
273:     _ nameIR `< ',' _ `> `( parameterIR* `) ';')
274:   = $callableId_IR(nameIR, parameterIR*)
```

<a id="callableid-of-externmethodprototype"></a>

## $callableId_of_externMethodPrototype

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The ordinary and ABSTRACT extern-method patterns have distinct second constructors. Both delegate their captured name and parameter list to $callableId; hence a given prototype selects one result.

**Dependencies/domain:** ABSTRACT constructor distinct; deterministic $callableId.

**Closed-call reduction review:** For a fixed closed finite prototype/parameter input, each name projection and ordered parameter-list traversal terminates; the constructor cases are disjoint. All selected right-hand sides normalize to the same call/constructor identifier or definition, joining every closed-call peak.

**Source:** spectec/specs/p4/5-typing/5.04-typing-relation.spectec:191, spectec/specs/p4/5-typing/5.04-typing-relation.spectec:194.

```spectec
191: def $callableId_of_externMethodPrototype(
192:     _ (_ name _ `( parameterList `)) ';')
193:   = $callableId(name, parameterList)
194: def $callableId_of_externMethodPrototype(
195:     _ ABSTRACT (_ name _ `( parameterList `)) ';')
196:   = $callableId(name, parameterList)
```

<a id="callableid-of-externmethodprototypeir"></a>

## $callableId_of_externMethodPrototypeIR

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The ordinary and ABSTRACT IR prototype constructors are disjoint, and each returns $callableId_IR of the uniquely extracted name and parameters.

**Dependencies/domain:** ABSTRACT constructor distinct; deterministic $callableId_IR.

**Closed-call reduction review:** For a fixed closed finite prototype/parameter input, each name projection and ordered parameter-list traversal terminates; the constructor cases are disjoint. All selected right-hand sides normalize to the same call/constructor identifier or definition, joining every closed-call peak.

**Source:** spectec/specs/p4/7-instantiation/7.07-inst-declaration.spectec:260, spectec/specs/p4/7-instantiation/7.07-inst-declaration.spectec:263, spectec/specs/p4/6-dynamic-runtime/6.0-domain.spectec:8, spectec/specs/p4/2-static-runtime/2.3.2-type-callable-aux.spectec:7.

```spectec
260: def $callableId_of_externMethodPrototypeIR(
261:     _ (_ nameIR `< _ ',' _ `> `( parameterListIR `)) ';')
262:   = $callableId_IR(nameIR, parameterListIR)
263: def $callableId_of_externMethodPrototypeIR(
264:     _ ABSTRACT (_ nameIR `< _ ',' _ `> `( parameterListIR `)) ';')
265:   = $callableId_IR(nameIR, parameterListIR)
```

<a id="callableid-prime"></a>

## $callableId_prime

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The _EMPTY, singleton parameter, and comma-extended parameter-list forms have different syntax shapes. The last form appends the final name to the recursively determined prefix, so finite well-formed lists have a unique ordered name sequence.

**Dependencies/domain:** well-formed finite parameter list; deterministic $name.

**Closed-call reduction review:** For a fixed closed finite prototype/parameter input, each name projection and ordered parameter-list traversal terminates; the constructor cases are disjoint. All selected right-hand sides normalize to the same call/constructor identifier or definition, joining every closed-call peak.

**Source:** spectec/specs/p4/2-static-runtime/2.0-domain.spectec:82, spectec/specs/p4/2-static-runtime/2.0-domain.spectec:83, spectec/specs/p4/2-static-runtime/2.0-domain.spectec:84.

```spectec
82: def $callableId'(_EMPTY) = eps
83: def $callableId'(_ _ _ name _) = $name(name)
84: def $callableId'(nonEmptyParameterList ',' (_ _ _ name _))
85:   = $callableId'(nonEmptyParameterList) ++ [ $name(name) ]
```

<a id="callable-externmethod"></a>

## $callable_externMethod

**Tool result:** MAYBE. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** GLOBAL maps to false and LOCAL to true; BLOCK computes whether the unique block kind is PARSER or CONTROL. The cursor constructors are disjoint and each branch has one Boolean value.

**Dependencies/domain:** valid cursor; unique TC.BLOCK.KIND.

**Closed-call reduction review:** For a closed ground constructor, the guards and constructor tests finish, select a unique clause, and yield a value without unbounded helper recursion. Any possible source-call peak joins at that value.

**Source:** spectec/specs/p4/5-typing/5.15.4-typing-callable-call.spectec:417, spectec/specs/p4/5-typing/5.15.4-typing-callable-call.spectec:418, spectec/specs/p4/5-typing/5.15.4-typing-callable-call.spectec:421.

```spectec
417: def $callable_externMethod(GLOBAL, TC) = false
418: def $callable_externMethod(BLOCK, TC)
419:   = (blockKind = PARSER) \/ (blockKind = CONTROL)
420:   -- if blockKind = TC.BLOCK.KIND
421: def $callable_externMethod(LOCAL, TC) = true
```

<a id="constructorid"></a>

## $constructorId

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The _EMPTY constructor parameter form returns an empty argument-name sequence; the parenthesized form delegates to $callableId. These forms are disjoint and the delegate is single-valued.

**Dependencies/domain:** deterministic $name and $callableId.

**Closed-call reduction review:** For a fixed closed finite prototype/parameter input, each name projection and ordered parameter-list traversal terminates; the constructor cases are disjoint. All selected right-hand sides normalize to the same call/constructor identifier or definition, joining every closed-call peak.

**Source:** spectec/specs/p4/2-static-runtime/2.0-domain.spectec:79, spectec/specs/p4/2-static-runtime/2.0-domain.spectec:80.

```spectec
79: def $constructorId(name, _EMPTY) = $name(name) `( eps `)
80: def $constructorId(name, `( parameterList `)) = $callableId(name, parameterList)
```

<a id="constructorid-of-externconstructorprototype"></a>

## $constructorId_of_externConstructorPrototype

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** One prototype pattern extracts its type identifier and parameter list and applies $callableId once; no second clause can assign another constructor ID.

**Dependencies/domain:** deterministic $callableId.

**Closed-call reduction review:** For a fixed closed finite prototype/parameter input, each name projection and ordered parameter-list traversal terminates; the constructor cases are disjoint. All selected right-hand sides normalize to the same call/constructor identifier or definition, joining every closed-call peak.

**Source:** spectec/specs/p4/5-typing/5.04-typing-relation.spectec:226.

```spectec
226: def $constructorId_of_externConstructorPrototype(
227:     _ typeIdentifier `( parameterList `) ';')
228:   = $callableId(typeIdentifier, parameterList)
```

<a id="constructor-of-externconstructorprototypeir"></a>

## $constructor_of_externConstructorPrototypeIR

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The only clause concatenates explicit and implicit type-parameter lists in their given order and constructs one EXTERN definition carrying the captured name, parameters and methods.

**Dependencies/domain:** finite ordered parameter lists.

**Closed-call reduction review:** For a fixed closed finite prototype/parameter input, each name projection and ordered parameter-list traversal terminates; the constructor cases are disjoint. All selected right-hand sides normalize to the same call/constructor identifier or definition, joining every closed-call peak.

**Source:** spectec/specs/p4/7-instantiation/7.07-inst-declaration.spectec:284.

```spectec
284: def $constructor_of_externConstructorPrototypeIR(
285:     typeParameterListIR_expl,
286:     externMethodPrototypeListIR,
287:     _ nameIR `< ',' typeParameterListIR_impl `> `( parameterIR* `) ';')
288:   = constructorDef
289:   -- if typeParameterListIR
290:       = typeParameterListIR_expl ++ typeParameterListIR_impl
291:   -- if constructorDef
292:       = EXTERN nameIR `< typeParameterListIR `>
293:           `( parameterIR* `) `{ externMethodPrototypeListIR `}
```

<a id="copy-e"></a>

## $copy_e

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** GLOBAL copies only GLOBAL; BLOCK copies GLOBAL and BLOCK; LOCAL copies all three layers. The cursor tags are pairwise distinct and record replacement selects fixed fields.

**Dependencies/domain:** valid cursor and record layers.

**Closed-call reduction review:** For a matching fixed closed record/list constructor, the right-hand side is a finite record update or explicit empty value and its empty helper has one normal form. If a required nonempty frame is absent, no root step exists. In either case there is no competing closed-call reduct.

**Source:** spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:69, spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:71, spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:74.

```spectec
69: def $copy_e(GLOBAL, EC_from, EC_to)
70:   = EC_to[ .GLOBAL = EC_from.GLOBAL ]
71: def $copy_e(BLOCK, EC_from, EC_to)
72:   = EC_to[ .GLOBAL = EC_from.GLOBAL ]
73:          [ .BLOCK = EC_from.BLOCK ]
74: def $copy_e(LOCAL, EC_from, EC_to)
75:   = EC_to[ .GLOBAL = EC_from.GLOBAL ]
76:          [ .BLOCK = EC_from.BLOCK ]
77:          [ .LOCAL = EC_from.LOCAL ]
```

<a id="directionless-trailing"></a>

## $directionless_trailing

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The wrapper reverses the finite direction list once and invokes the Boolean scan from true; its only possible result is the scan result.

**Dependencies/domain:** deterministic $rev_ and $directionless_trailing'.

**Closed-call reduction review:** Finite list reversal is implemented by List.rev and by a strict-tail accumulator; the subsequent test or Boolean scan is finite and has disjoint cases. Every reduction of this closed call reaches the same Boolean normal form.

**Source:** spectec/specs/p4/5-typing/5.03-typing-wellformed.spectec:527, spectec/specs/p4/0-aux/0.0-stdlib.spectec:1.

```spectec
527: def $directionless_trailing(direction*)
528:   = $directionless_trailing'(true, $rev_<direction>(direction*))
```

<a id="directionless-trailing-prime"></a>

## $directionless_trailing_prime

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The empty list returns true; _EMPTY heads preserve true or return false according to the Boolean flag; a non-_EMPTY head sets the flag false. The nonempty guard excludes the _EMPTY branches, and recursion shortens the finite list.

**Dependencies/domain:** finite direction list; decidable constructor inequality.

**Closed-call reduction review:** Finite list reversal is implemented by List.rev and by a strict-tail accumulator; the subsequent test or Boolean scan is finite and has disjoint cases. Every reduction of this closed call reaches the same Boolean normal form.

**Source:** spectec/specs/p4/5-typing/5.03-typing-wellformed.spectec:530, spectec/specs/p4/5-typing/5.03-typing-wellformed.spectec:531, spectec/specs/p4/5-typing/5.03-typing-wellformed.spectec:533, spectec/specs/p4/5-typing/5.03-typing-wellformed.spectec:534.

```spectec
530: def $directionless_trailing'(_, eps) = true
531: def $directionless_trailing'(true, _EMPTY :: direction_t*)
532:   = $directionless_trailing'(true, direction_t*)
533: def $directionless_trailing'(false, _EMPTY :: direction_t*) = false
534: def $directionless_trailing'(_, direction_h :: direction_t*)
535:   = $directionless_trailing'(false, direction_t*)
536:   -- if direction_h =/= _EMPTY
```

<a id="ebpf-setup-headers-argument"></a>

## $eBPF_setup_headers_argument

**Tool result:** YES. **Review verdict:** UNKNOWN. **Classification:** unresolved.

**Definition and overlap check:** The single rule reads main as PACKAGE, finds the H type argument and constructs the fixed headers argument. Missing main or H prevents a derivation; successful lookups fix the argument.

**Dependencies/domain:** finite functional ARCH.STORE and theta; deterministic $find_object_e and $find_map.

**Closed-call reduction review:** The earlier proof uses the interpreter’s functional-map contract. The declared raw source type is a set of key/value pairs (`spectec/specs/p4/0-aux/0.0-stdlib.spectec:253`), and a unique-key invariant or a closed-call joinability proof for every raw typed map was not established; this requested confluence verdict is therefore unresolved.

**Source:** spectec/specs/p4/9-arch/9.B-ebpf.spectec:71, spectec/targets/p4/builtins/maps.ml:45.

```spectec
71: def $eBPF_setup_headers_argument(ARCH) = argumentIR_headers
72:   -- if PACKAGE `< theta `> `{ _ `}
73:       = $find_object_e(ARCH, [ "main" ])
74:   -- if typeIR_headers = $find_map<typeId, typeIR>(theta, "H")
75:   -- if argumentIR_headers
76:       = ('.' "headers") '#' `( typeIR_headers DYN `)
```

<a id="empty-store"></a>

## $empty_store

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The only rule returns the builtin empty map, whose finite-map representation is uniquely empty.

**Dependencies/domain:** deterministic $empty_map.

**Closed-call reduction review:** For a matching fixed closed record/list constructor, the right-hand side is a finite record update or explicit empty value and its empty helper has one normal form. If a required nonempty frame is absent, no root step exists. In either case there is no competing closed-call reduct.

**Source:** spectec/specs/p4/7-instantiation/7.01.2-dynamic-store.spectec:13, spectec/specs/p4/0-aux/0.0-stdlib.spectec:258.

```spectec
13: def $empty_store = store
14:   -- if store = $empty_map<objectId, object>
```

<a id="enter-e"></a>

## $enter_e

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole equation prepends $empty_frame to LOCAL.FRAMES, so a fixed context has one entered context.

**Dependencies/domain:** deterministic $empty_frame; finite frame stack.

**Closed-call reduction review:** For a matching fixed closed record/list constructor, the right-hand side is a finite record update or explicit empty value and its empty helper has one normal form. If a required nonempty frame is absent, no root step exists. In either case there is no competing closed-call reduct.

**Source:** spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:35.

```spectec
35: def $enter_e(EC) = EC[ .LOCAL.FRAMES = $empty_frame :: EC.LOCAL.FRAMES ]
```

<a id="exit-e"></a>

## $exit_e

**Tool result:** MAYBE. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole equation removes the unique head of a nonempty LOCAL.FRAMES list. Empty stacks are stuck, not an alternative result.

**Dependencies/domain:** nonempty finite frame stack.

**Closed-call reduction review:** For a matching fixed closed record/list constructor, the right-hand side is a finite record update or explicit empty value and its empty helper has one normal form. If a required nonempty frame is absent, no root step exists. In either case there is no competing closed-call reduct.

**Source:** spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:40.

```spectec
40: def $exit_e(EC) = EC[ .LOCAL.FRAMES = frame_t* ]
41:   -- if EC.LOCAL.FRAMES = frame_h :: frame_t*
```

<a id="find-archstate-e"></a>

## $find_archState_e

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole projection returns ARCH.STATE; the architecture record has one STATE field.

**Dependencies/domain:** well-formed arch record.

**Closed-call reduction review:** For a matching fixed closed record/list constructor, the right-hand side is a finite record update or explicit empty value and its empty helper has one normal form. If a required nonempty frame is absent, no root step exists. In either case there is no competing closed-call reduct.

**Source:** spectec/specs/p4/8-dynamic/8.01.2-eval-arch.spectec:30.

```spectec
30: def $find_archState_e(ARCH) = ARCH.STATE
```

<a id="find-objectstate-e"></a>

## $find_objectState_e

**Tool result:** MAYBE. **Review verdict:** UNKNOWN. **Classification:** unresolved.

**Definition and overlap check:** When the unique looked-up object has the EXTERN shape, its objectState field is returned. The `otherwise` clause yields eps only when that earlier rule cannot derive, so the two outputs cannot arise from the same lookup.

**Dependencies/domain:** deterministic $find_object_e; ordered otherwise semantics; finite functional store.

**Closed-call reduction review:** The earlier proof uses the interpreter’s functional-map contract. The declared raw source type is a set of key/value pairs (`spectec/specs/p4/0-aux/0.0-stdlib.spectec:253`), and a unique-key invariant or a closed-call joinability proof for every raw typed map was not established; this requested confluence verdict is therefore unresolved.

**Source:** spectec/specs/p4/8-dynamic/8.01.2-eval-arch.spectec:53, spectec/specs/p4/8-dynamic/8.01.2-eval-arch.spectec:56, spectec/targets/p4/builtins/maps.ml:45.

```spectec
53: def $find_objectState_e(ARCH, objectId) = objectState
54:   -- if externObject = $find_object_e(ARCH, objectId)
55:   -- if EXTERN _ `< _ `> `{ objectState _ _ `} = externObject
56: def $find_objectState_e(ARCH, objectId) = eps
57:   -- otherwise
```

<a id="find-object-e"></a>

## $find_object_e

**Tool result:** YES. **Review verdict:** UNKNOWN. **Classification:** unresolved.

**Definition and overlap check:** The only equation delegates to $find_map on ARCH.STORE; a finite functional store has at most one binding per objectId and lookup returns a unique option.

**Dependencies/domain:** finite functional store; deterministic $find_map.

**Closed-call reduction review:** The earlier proof uses the interpreter’s functional-map contract. The declared raw source type is a set of key/value pairs (`spectec/specs/p4/0-aux/0.0-stdlib.spectec:253`), and a unique-key invariant or a closed-call joinability proof for every raw typed map was not established; this requested confluence verdict is therefore unresolved.

**Source:** spectec/specs/p4/8-dynamic/8.01.2-eval-arch.spectec:34, spectec/targets/p4/builtins/maps.ml:45.

```spectec
34: def $find_object_e(ARCH, objectId)
35:   = $find_map<objectId, object>(ARCH.STORE, objectId)
```

<a id="find-object-qualified-e"></a>

## $find_object_qualified_e

**Tool result:** YES. **Review verdict:** UNKNOWN. **Classification:** unresolved.

**Definition and overlap check:** The single wrapper calls $find_object_e with exactly the supplied qualified objectId, preserving its unique optional result.

**Dependencies/domain:** deterministic $find_object_e.

**Closed-call reduction review:** The earlier proof uses the interpreter’s functional-map contract. The declared raw source type is a set of key/value pairs (`spectec/specs/p4/0-aux/0.0-stdlib.spectec:253`), and a unique-key invariant or a closed-call joinability proof for every raw typed map was not established; this requested confluence verdict is therefore unresolved.

**Source:** spectec/specs/p4/8-dynamic/8.01.2-eval-arch.spectec:38.

```spectec
38: def $find_object_qualified_e(ARCH, objectId)
39:   = $find_object_e(ARCH, objectId)
```

<a id="find-parserstate-e"></a>

## $find_parserState_e

**Tool result:** YES. **Review verdict:** UNKNOWN. **Classification:** unresolved.

**Definition and overlap check:** The only equation looks up nameIR in BLOCK.STATE; a finite functional state map yields one optional parser state.

**Dependencies/domain:** finite functional state map; deterministic $find_map.

**Closed-call reduction review:** The earlier proof uses the interpreter’s functional-map contract. The declared raw source type is a set of key/value pairs (`spectec/specs/p4/0-aux/0.0-stdlib.spectec:253`), and a unique-key invariant or a closed-call joinability proof for every raw typed map was not established; this requested confluence verdict is therefore unresolved.

**Source:** spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:273, spectec/targets/p4/builtins/maps.ml:45.

```spectec
273: def $find_parserState_e(EC, nameIR)
274:   = $find_map<nameIR, parserStateIR>(EC.BLOCK.STATE, nameIR)
```

<a id="find-store"></a>

## $find_store

**Tool result:** MAYBE. **Review verdict:** UNKNOWN. **Classification:** unresolved.

**Definition and overlap check:** The single clause succeeds only when $find_map returns an object. On a missing key it has no result; on a present key the functional store fixes the object.

**Dependencies/domain:** finite functional store; deterministic $find_map; present key for success.

**Closed-call reduction review:** The earlier proof uses the interpreter’s functional-map contract. The declared raw source type is a set of key/value pairs (`spectec/specs/p4/0-aux/0.0-stdlib.spectec:253`), and a unique-key invariant or a closed-call joinability proof for every raw typed map was not established; this requested confluence verdict is therefore unresolved.

**Source:** spectec/specs/p4/7-instantiation/7.01.2-dynamic-store.spectec:32, spectec/targets/p4/builtins/maps.ml:45.

```spectec
32: def $find_store(store, objectId) = object
33:   -- if object = $find_map<objectId, object>(store, objectId)
```

<a id="find-typedef-e"></a>

## $find_typeDef_e

**Tool result:** YES. **Review verdict:** UNKNOWN. **Classification:** unresolved.

**Definition and overlap check:** Bare and dotted prefixes are distinct input forms, but both look up the same name in GLOBAL.TYPE. Each finite functional lookup returns one optional definition.

**Dependencies/domain:** prefix constructors disjoint; finite functional type map; deterministic $find_map.

**Closed-call reduction review:** The earlier proof uses the interpreter’s functional-map contract. The declared raw source type is a set of key/value pairs (`spectec/specs/p4/0-aux/0.0-stdlib.spectec:253`), and a unique-key invariant or a closed-call joinability proof for every raw typed map was not established; this requested confluence verdict is therefore unresolved.

**Source:** spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:172, spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:174, spectec/targets/p4/builtins/maps.ml:45.

```spectec
172: def $find_typeDef_e(_, EC, _BARE nameIR)
173:   = $find_map<typeId, typeDefIR>(EC.GLOBAL.TYPE, nameIR)
174: def $find_typeDef_e(_, EC, '.' nameIR)
175:   = $find_map<typeId, typeDefIR>(EC.GLOBAL.TYPE, nameIR)
```

<a id="find-type-e"></a>

## $find_type_e

**Tool result:** MAYBE. **Review verdict:** UNKNOWN. **Classification:** unresolved.

**Definition and overlap check:** BLOCK performs one lookup. For LOCAL, a present local type is returned; only an absent local type permits the BLOCK fallback. An option cannot be both present and eps, so the two LOCAL clauses cannot disagree. GLOBAL has no clause.

**Dependencies/domain:** finite functional type maps; deterministic $find_map; option constructors disjoint.

**Closed-call reduction review:** The earlier proof uses the interpreter’s functional-map contract. The declared raw source type is a set of key/value pairs (`spectec/specs/p4/0-aux/0.0-stdlib.spectec:253`), and a unique-key invariant or a closed-call joinability proof for every raw typed map was not established; this requested confluence verdict is therefore unresolved.

**Source:** spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:181, spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:183, spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:185, spectec/targets/p4/builtins/maps.ml:45.

```spectec
181: def $find_type_e(BLOCK, EC, nameIR)
182:   = $find_map<typeId, typeIR>(EC.BLOCK.TYPE, nameIR)
183: def $find_type_e(LOCAL, EC, nameIR) = typeIR
184:   -- if typeIR = $find_map<typeId, typeIR>(EC.LOCAL.TYPE, nameIR)
185: def $find_type_e(LOCAL, EC, nameIR)
186:   = $find_type_e(BLOCK, EC, nameIR)
187:   -- if eps = $find_map<typeId, typeIR>(EC.LOCAL.TYPE, nameIR)
```

<a id="find-var-e"></a>

## $find_var_e

**Tool result:** MAYBE. **Review verdict:** UNKNOWN. **Classification:** unresolved.

**Definition and overlap check:** A dotted name always uses GLOBAL. Bare GLOBAL and BLOCK use their corresponding frame; BLOCK falls back only if its lookup is eps. Bare LOCAL uses first-hit $find_maps and falls back only on eps. Present and absent option premises exclude competing successful outputs.

**Dependencies/domain:** finite functional frames; ordered first-hit $find_maps; option constructors disjoint.

**Closed-call reduction review:** The earlier proof uses the interpreter’s functional-map contract. The declared raw source type is a set of key/value pairs (`spectec/specs/p4/0-aux/0.0-stdlib.spectec:253`), and a unique-key invariant or a closed-call joinability proof for every raw typed map was not established; this requested confluence verdict is therefore unresolved.

**Source:** spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:153, spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:155, spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:157, spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:159, spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:162, spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:164, spectec/targets/p4/builtins/maps.ml:45, spectec/targets/p4/builtins/maps.ml:53.

```spectec
153: def $find_var_e('.' id, p, EC) = value
154:   -- if value = $find_map<id, value>(EC.GLOBAL.FRAME, id)
155: def $find_var_e(_BARE id, GLOBAL, EC) = value
156:   -- if value = $find_map<id, value>(EC.GLOBAL.FRAME, id)
157: def $find_var_e(_BARE id, BLOCK, EC) = value
158:   -- if value = $find_map<id, value>(EC.BLOCK.FRAME, id)
159: def $find_var_e(_BARE id, BLOCK, EC)
160:   = $find_var_e(_BARE id, GLOBAL, EC)
161:   -- if eps = $find_map<id, value>(EC.BLOCK.FRAME, id)
162: def $find_var_e(_BARE id, LOCAL, EC) = value
163:   -- if value = $find_maps<id, value>(EC.LOCAL.FRAMES, id)
164: def $find_var_e(_BARE id, LOCAL, EC)
165:   = $find_var_e(_BARE id, BLOCK, EC)
166:   -- if eps = $find_maps<id, value>(EC.LOCAL.FRAMES, id)
```

<a id="fresh-typeids"></a>

## $fresh_typeIds

**Tool result:** YES. **Review verdict:** UNKNOWN. **Classification:** unresolved.

**Definition and overlap check:** For n>0 the recursive rule calls a stateful $fresh_typeId provider. The source signature exposes only n, while the output depends on the hidden provider state. The zero case is fixed; a bare nat→list single-valued claim needs a state parameter or an explicit alpha-equivalence quotient.

**Dependencies/domain:** hidden fresh-ID issuer state; possible alpha-equivalence quotient.

**Closed-call reduction review:** The unresolved source dependency prevents a closed-call joining proof.

**Source:** spectec/specs/p4/2-static-runtime/2.0-domain.spectec:54, spectec/specs/p4/2-static-runtime/2.0-domain.spectec:55, spectec/targets/p4/builtins/fresh.ml:10, spectec/targets/p4/builtins/fresh.ml:20, spectec/lib/rewrite/translate/gensym.ml:1.

```spectec
54: def $fresh_typeIds(0) = eps
55: def $fresh_typeIds(n) = $fresh_typeId() :: $fresh_typeIds(n')
56:   -- if n =/= 0
57:   -- if n' = $(n - 1)
```

<a id="inherit-e"></a>

## $inherit_e

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** GLOBAL resets BLOCK and LOCAL from fixed empty components, BLOCK resets LOCAL alone, and LOCAL returns the input. Cursor constructors separate the three clauses; each record update has one result.

**Dependencies/domain:** deterministic empty theta/callable/state/frame values.

**Closed-call reduction review:** For a matching fixed closed record/list constructor, the right-hand side is a finite record update or explicit empty value and its empty helper has one normal form. If a required nonempty frame is absent, no root step exists. In either case there is no competing closed-call reduct.

**Source:** spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:50, spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:58, spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:61.

```spectec
50: def $inherit_e(GLOBAL, EC)
51:   = EC[ .BLOCK = blockEvalLayer ][ .LOCAL = localEvalLayer ]
52:   -- if blockEvalLayer = { TYPE $empty_theta,
53:                            CALLABLE $empty_callableDefEnv,
54:                            STATE $empty_stateEnv,
55:                            FRAME $empty_frame }
56:   -- if localEvalLayer = { TYPE $empty_theta,
57:                            FRAMES ([ $empty_frame ]) }
58: def $inherit_e(BLOCK, EC) = EC[ .LOCAL = localEvalLayer ]
59:   -- if localEvalLayer = { TYPE $empty_theta,
60:                            FRAMES ([ $empty_frame ]) }
61: def $inherit_e(LOCAL, EC) = EC
```

<a id="is-non-fallthrough-switchcaseir"></a>

## $is_non_fallthrough_switchCaseIR

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** A switch case with a block maps to true; the syntactically empty body maps to false. The two case shapes are disjoint.

**Dependencies/domain:** blockStatementIR not empty syntax.

**Closed-call reduction review:** For a closed ground constructor, the guards and constructor tests finish, select a unique clause, and yield a value without unbounded helper recursion. Any possible source-call peak joins at that value.

**Source:** spectec/specs/p4/8-dynamic/8.06-eval-statement.spectec:744, spectec/specs/p4/8-dynamic/8.06-eval-statement.spectec:745.

```spectec
744: def $is_non_fallthrough_switchCaseIR(switchLabelIR ':' blockStatementIR) = true
745: def $is_non_fallthrough_switchCaseIR(switchLabelIR ':' ) = false
```

<a id="join-flow"></a>

## $join_flow

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** Equal RET/RET uses the first rule. The `otherwise` CONT clause applies only when that rule cannot, so equal RET cannot also produce CONT.

**Dependencies/domain:** ordered otherwise semantics.

**Closed-call reduction review:** For a closed ground constructor, the guards and constructor tests finish, select a unique clause, and yield a value without unbounded helper recursion. Any possible source-call peak joins at that value.

**Source:** spectec/specs/p4/5-typing/5.00.1-flow.spectec:11, spectec/specs/p4/5-typing/5.00.1-flow.spectec:12.

```spectec
11: def $join_flow(RET, RET) = RET
12: def $join_flow(f_a, f_b) = CONT
13:   -- otherwise
```

<a id="lift-basetypeir"></a>

## $lift_baseTypeIR

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** Each base-type constructor selects its matching copy rule. ERROR appears twice, but both identical clauses yield ERROR, so that critical overlap joins immediately; INT and INT<w> are different constructors.

**Dependencies/domain:** disjoint base-type constructors except identical ERROR duplicate.

**Closed-call reduction review:** The base-type constructors select one copy rule. The two ERROR rules have exactly the same right-hand side, so their only source root peak joins in one step; there are no helper calls.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:151, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:152, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:153, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:154, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:155, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:156, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:157, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:158, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:159.

```spectec
151: def $lift_baseTypeIR(BOOL) = BOOL
152: def $lift_baseTypeIR(ERROR) = ERROR
153: def $lift_baseTypeIR(ERROR) = ERROR
154: def $lift_baseTypeIR(MATCH_KIND) = MATCH_KIND
155: def $lift_baseTypeIR(STRING) = STRING
156: def $lift_baseTypeIR(INT) = INT
157: def $lift_baseTypeIR(INT `< w `>) = INT `< w `>
158: def $lift_baseTypeIR(BIT `< w `>) = BIT `< w `>
159: def $lift_baseTypeIR(VARBIT `< w `>) = VARBIT `< w `>
```

<a id="lift-breakstatementir"></a>

## $lift_breakStatementIR

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole source pattern extracts or reproduces the BREAK statement including semicolon; no second clause for this symbol can produce a competing result from the same constructor.

**Dependencies/domain:** well-sorted input constructor.

**Closed-call reduction review:** On a fixed closed finite IR input, any applicable clause performs a finite constructor lift; its named list/name helpers reduce through disjoint cases or strict-tail folds to one normal form. A failed premise leaves no competing root reduct, so all available closed-call reductions join.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1430.

```spectec
1430: def $lift_breakStatementIR(BREAK ';') = BREAK ';'
```

<a id="lift-constoptir"></a>

## $lift_constOptIR

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The eps and CONST constructors are disjoint; the two clauses return _EMPTY and CONST respectively, so each optional input has one result.

**Dependencies/domain:** well-sorted input constructor.

**Closed-call reduction review:** On a fixed closed finite IR input, any applicable clause performs a finite constructor lift; its named list/name helpers reduce through disjoint cases or strict-tail folds to one normal form. A failed premise leaves no competing root reduct, so all available closed-call reductions join.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2386, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2387.

```spectec
2386: def $lift_constOptIR(eps) = _EMPTY
2387: def $lift_constOptIR(CONST) = CONST
```

<a id="lift-constantinitializerir-as-initializer"></a>

## $lift_constantInitializerIR_as_initializer

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The only _VALUE initializer clause lifts the captured value and wraps its result after `=`. The value lift has one eps result, so this source output is fixed even though that debug placeholder loses content.

**Dependencies/domain:** deterministic $lift_value.

**Closed-call reduction review:** On a fixed closed finite IR input, any applicable clause performs a finite constructor lift; its named list/name helpers reduce through disjoint cases or strict-tail folds to one normal form. A failed premise leaves no competing root reduct, so all available closed-call reductions join.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:469.

```spectec
469: def $lift_constantInitializerIR_as_initializer('=' _VALUE value)
470:   = '=' expression
471:   -- if expression = $lift_value(value)
```

<a id="lift-constantinitializeroptir-as-initializeropt"></a>

## $lift_constantInitializerOptIR_as_initializerOpt

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The empty option maps to _EMPTY. A present initializer selects the other clause and inherits the single output of $lift_constantInitializerIR_as_initializer; option constructors are disjoint.

**Dependencies/domain:** option constructors disjoint; deterministic initializer lift.

**Closed-call reduction review:** On a fixed closed finite IR input, any applicable clause performs a finite constructor lift; its named list/name helpers reduce through disjoint cases or strict-tail folds to one normal form. A failed premise leaves no competing root reduct, so all available closed-call reductions join.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:475, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:476.

```spectec
475: def $lift_constantInitializerOptIR_as_initializerOpt(eps) = _EMPTY
476: def $lift_constantInitializerOptIR_as_initializerOpt(constantInitializerIR)
477:   = $lift_constantInitializerIR_as_initializer(constantInitializerIR)
```

<a id="lift-continuestatementir"></a>

## $lift_continueStatementIR

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole source pattern extracts or reproduces the CONTINUE statement including semicolon; no second clause for this symbol can produce a competing result from the same constructor.

**Dependencies/domain:** well-sorted input constructor.

**Closed-call reduction review:** On a fixed closed finite IR input, any applicable clause performs a finite constructor lift; its named list/name helpers reduce through disjoint cases or strict-tail folds to one normal form. A failed premise leaves no competing root reduct, so all available closed-call reductions join.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1431.

```spectec
1431: def $lift_continueStatementIR(CONTINUE ';') = CONTINUE ';'
```

<a id="lift-defaultexpressionir"></a>

## $lift_defaultExpressionIR

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole source pattern extracts or reproduces the default ellipsis expression; no second clause for this symbol can produce a competing result from the same constructor.

**Dependencies/domain:** well-sorted input constructor.

**Closed-call reduction review:** On a fixed closed finite IR input, any applicable clause performs a finite constructor lift; its named list/name helpers reduce through disjoint cases or strict-tail folds to one normal form. A failed premise leaves no competing root reduct, so all available closed-call reductions join.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:589.

```spectec
589: def $lift_defaultExpressionIR('...') = '...'
```

<a id="lift-emptystatementir"></a>

## $lift_emptyStatementIR

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole source pattern extracts or reproduces the empty semicolon statement; no second clause for this symbol can produce a competing result from the same constructor.

**Dependencies/domain:** well-sorted input constructor.

**Closed-call reduction review:** On a fixed closed finite IR input, any applicable clause performs a finite constructor lift; its named list/name helpers reduce through disjoint cases or strict-tail folds to one normal form. A failed premise leaves no competing root reduct, so all available closed-call reductions join.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1153.

```spectec
1153: def $lift_emptyStatementIR(';') = ';'
```

<a id="lift-erroraccessexpressionir"></a>

## $lift_errorAccessExpressionIR

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole ERROR.name clause invokes the name-to-member lift once; that lift inherits the reserved-word split with an `otherwise` fallback, so the member is fixed.

**Dependencies/domain:** deterministic $lift_nameIR_as_member.

**Closed-call reduction review:** On a fixed closed finite IR input, any applicable clause performs a finite constructor lift; its named list/name helpers reduce through disjoint cases or strict-tail folds to one normal form. A failed premise leaves no competing root reduct, so all available closed-call reductions join.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:728.

```spectec
728: def $lift_errorAccessExpressionIR(ERROR '.' nameIR)
729:   = ERROR '.' member
730:   -- if member = $lift_nameIR_as_member(nameIR)
```

<a id="lift-errordeclarationir"></a>

## $lift_errorDeclarationIR

**Tool result:** MAYBE. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The only ERROR declaration clause lifts each name and unflattens the resulting ordered list. The list must be nonempty for $unflatten_nameList to succeed; a successful derivation has one output.

**Dependencies/domain:** nonempty name list for success; deterministic name lift and unflatten.

**Closed-call reduction review:** On a fixed closed finite IR input, any applicable clause performs a finite constructor lift; its named list/name helpers reduce through disjoint cases or strict-tail folds to one normal form. A failed premise leaves no competing root reduct, so all available closed-call reductions join.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1746.

```spectec
1746: def $lift_errorDeclarationIR(ERROR `{ nameIR* `})
1747:   = ERROR `{ nameList `}
1748:   -- if nameList
1749:       = $lift_nameListIR_as_nonTypeNameList(nameIR*)
```

<a id="lift-exitstatementir"></a>

## $lift_exitStatementIR

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole source pattern extracts or reproduces the EXIT statement including semicolon; no second clause for this symbol can produce a competing result from the same constructor.

**Dependencies/domain:** well-sorted input constructor.

**Closed-call reduction review:** On a fixed closed finite IR input, any applicable clause performs a finite constructor lift; its named list/name helpers reduce through disjoint cases or strict-tail folds to one normal form. A failed premise leaves no competing root reduct, so all available closed-call reductions join.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1250.

```spectec
1250: def $lift_exitStatementIR(EXIT ';') = EXIT ';'
```

<a id="lift-literalexpressionir"></a>

## $lift_literalExpressionIR

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole source pattern extracts or reproduces the literal expression; no second clause for this symbol can produce a competing result from the same constructor.

**Dependencies/domain:** well-sorted input constructor.

**Closed-call reduction review:** On a fixed closed finite IR input, any applicable clause performs a finite constructor lift; its named list/name helpers reduce through disjoint cases or strict-tail folds to one normal form. A failed premise leaves no competing root reduct, so all available closed-call reductions join.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:561.

```spectec
561: def $lift_literalExpressionIR(literalExpression) = literalExpression
```

<a id="lift-matchkinddeclarationir"></a>

## $lift_matchKindDeclarationIR

**Tool result:** MAYBE. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The only MATCH_KIND declaration clause lifts its ordered names and emits an empty annotation suffix. A successful name-list unflatten requires at least one name and has one result.

**Dependencies/domain:** nonempty name list for success; deterministic name lift and unflatten.

**Closed-call reduction review:** On a fixed closed finite IR input, any applicable clause performs a finite constructor lift; its named list/name helpers reduce through disjoint cases or strict-tail folds to one normal form. A failed premise leaves no competing root reduct, so all available closed-call reductions join.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1759.

```spectec
1759: def $lift_matchKindDeclarationIR(MATCH_KIND `{ nameIR* `})
1760:   = MATCH_KIND `{ nameList _EMPTY `}
1761:   -- if nameList
1762:       = $lift_nameListIR_as_nonTypeNameList(nameIR*)
```

<a id="lift-nameir-as-identifier"></a>

## $lift_nameIR_as_identifier

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole source pattern extracts or reproduces the nameIR text wrapped in _ID; no second clause for this symbol can produce a competing result from the same constructor.

**Dependencies/domain:** well-sorted input constructor.

**Closed-call reduction review:** On a fixed closed finite IR input, any applicable clause performs a finite constructor lift; its named list/name helpers reduce through disjoint cases or strict-tail folds to one normal form. A failed premise leaves no competing root reduct, so all available closed-call reductions join.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:10.

```spectec
10: def $lift_nameIR_as_identifier(nameIR) = _ID nameIR
```

<a id="lift-nameir-as-member"></a>

## $lift_nameIR_as_member

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** This wrapper delegates once to $lift_nameIR_as_nonTypeName, so the reserved-name rule or its otherwise branch fixes the member.

**Dependencies/domain:** deterministic $lift_nameIR_as_nonTypeName.

**Closed-call reduction review:** On a fixed closed finite IR input, any applicable clause performs a finite constructor lift; its named list/name helpers reduce through disjoint cases or strict-tail folds to one normal form. A failed premise leaves no competing root reduct, so all available closed-call reductions join.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:122.

```spectec
122: def $lift_nameIR_as_member(nameIR)
123:   = $lift_nameIR_as_nonTypeName(nameIR)
```

<a id="lift-nameir-as-nontypename"></a>

## $lift_nameIR_as_nonTypeName

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** Seven distinct reserved strings map to their keyword constructors; every other text takes the _ID branch guarded by `otherwise`. Thus a reserved string cannot also yield _ID.

**Dependencies/domain:** ordered otherwise semantics; distinct literal texts.

**Closed-call reduction review:** On closed text, exactly one reserved literal clause or the guarded otherwise clause applies. Its constructor result is already normal, so all source-call reductions join after one step.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:28, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:29, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:30, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:31, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:32, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:33, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:34, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:35.

```spectec
28: def $lift_nameIR_as_nonTypeName("apply") = APPLY
29: def $lift_nameIR_as_nonTypeName("key") = KEY
30: def $lift_nameIR_as_nonTypeName("actions") = ACTIONS
31: def $lift_nameIR_as_nonTypeName("state") = STATE
32: def $lift_nameIR_as_nonTypeName("entries") = ENTRIES
33: def $lift_nameIR_as_nonTypeName("type") = TYPE
34: def $lift_nameIR_as_nonTypeName("priority") = PRIORITY
35: def $lift_nameIR_as_nonTypeName(nameIR) = _ID nameIR
36:   -- otherwise
```

<a id="lift-nameir-as-tablecustomname"></a>

## $lift_nameIR_as_tableCustomName

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** Four distinct table-property names select keyword constructors; every other text takes the _ID `otherwise` clause. The guarded fallback excludes a second result.

**Dependencies/domain:** ordered otherwise semantics; distinct literal texts.

**Closed-call reduction review:** On closed text, exactly one table-keyword literal clause or the guarded otherwise clause applies. Its constructor result is already normal, so all source-call reductions join after one step.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:83, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:84, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:85, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:86, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:87.

```spectec
83: def $lift_nameIR_as_tableCustomName("apply") = APPLY
84: def $lift_nameIR_as_tableCustomName("state") = STATE
85: def $lift_nameIR_as_tableCustomName("type") = TYPE
86: def $lift_nameIR_as_tableCustomName("priority") = PRIORITY
87: def $lift_nameIR_as_tableCustomName(nameIR) = _ID nameIR
88:   -- otherwise
```

<a id="lift-nameir-as-typeidentifier"></a>

## $lift_nameIR_as_typeIdentifier

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole source pattern extracts or reproduces the nameIR text wrapped in _TID; no second clause for this symbol can produce a competing result from the same constructor.

**Dependencies/domain:** well-sorted input constructor.

**Closed-call reduction review:** On a fixed closed finite IR input, any applicable clause performs a finite constructor lift; its named list/name helpers reduce through disjoint cases or strict-tail folds to one normal form. A failed premise leaves no competing root reduct, so all available closed-call reductions join.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:17.

```spectec
17: def $lift_nameIR_as_typeIdentifier(nameIR) = _TID nameIR
```

<a id="lift-nameir-as-typename"></a>

## $lift_nameIR_as_typeName

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The only equation delegates to $lift_nameIR_as_typeIdentifier, which wraps the text in one _TID constructor.

**Dependencies/domain:** deterministic $lift_nameIR_as_typeIdentifier.

**Closed-call reduction review:** On a fixed closed finite IR input, any applicable clause performs a finite constructor lift; its named list/name helpers reduce through disjoint cases or strict-tail folds to one normal form. A failed premise leaves no competing root reduct, so all available closed-call reductions join.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:59.

```spectec
59: def $lift_nameIR_as_typeName(nameIR)
60:   = $lift_nameIR_as_typeIdentifier(nameIR)
```

<a id="lift-namelistir-as-nontypenamelist"></a>

## $lift_nameListIR_as_nonTypeNameList

**Tool result:** MAYBE. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The rule maps each text to one non-type name and then unflattens the ordered sequence. Its helper requires a nonempty sequence; whenever it succeeds, induction on that sequence fixes the nameList.

**Dependencies/domain:** nonempty input for success; deterministic name lift and $unflatten_nameList.

**Closed-call reduction review:** On a fixed closed finite IR input, any applicable clause performs a finite constructor lift; its named list/name helpers reduce through disjoint cases or strict-tail folds to one normal form. A failed premise leaves no competing root reduct, so all available closed-call reductions join.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:111.

```spectec
111: def $lift_nameListIR_as_nonTypeNameList(nameIR*)
112:   = nameList
113:   -- if (nonTypeName = $lift_nameIR_as_nonTypeName(nameIR))*
114:   -- if nameList
115:       = $unflatten_nameList(nonTypeName*)
```

<a id="lift-nametypeir"></a>

## $lift_nameTypeIR

**Tool result:** MAYBE. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The only _NAME typeId clause lifts that typeId to a type name; the delegated _TID constructor is unique.

**Dependencies/domain:** deterministic $lift_nameIR_as_typeName.

**Closed-call reduction review:** On a fixed closed finite IR input, any applicable clause performs a finite constructor lift; its named list/name helpers reduce through disjoint cases or strict-tail folds to one normal form. A failed premise leaves no competing root reduct, so all available closed-call reductions join.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:176.

```spectec
176: def $lift_nameTypeIR(_NAME typeId) = typeName
177:   -- if typeName = $lift_nameIR_as_typeName(typeId)
```

<a id="lift-namedvalueir"></a>

## $lift_namedValueIR

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole named-value pattern lifts the name and value independently and combines them as a named expression. Both helpers have one result, including the value lift’s eps debug result.

**Dependencies/domain:** deterministic name and value lifts.

**Closed-call reduction review:** On a fixed closed finite IR input, any applicable clause performs a finite constructor lift; its named list/name helpers reduce through disjoint cases or strict-tail folds to one normal form. A failed premise leaves no competing root reduct, so all available closed-call reductions join.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:528.

```spectec
528: def $lift_namedValueIR(
529:     nameIR '=' value)
530:   = nonTypeName '=' expression
531:   -- if nonTypeName = $lift_nameIR_as_nonTypeName(nameIR)
532:   -- if expression = $lift_value(value)
```

<a id="lift-namedvaluelistir"></a>

## $lift_namedValueListIR

**Tool result:** MAYBE. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The rule maps each named value in order, then uses the nonempty named-expression unflatten. On a nonempty list, the element lifts and comma fold each have one result; an empty list is stuck.

**Dependencies/domain:** nonempty input for success; deterministic named-value lift and unflatten.

**Closed-call reduction review:** On a fixed closed finite IR input, any applicable clause performs a finite constructor lift; its named list/name helpers reduce through disjoint cases or strict-tail folds to one normal form. A failed premise leaves no competing root reduct, so all available closed-call reductions join.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:539.

```spectec
539: def $lift_namedValueListIR(namedValueIR*)
540:   = namedExpressionList
541:   -- if (namedExpression = $lift_namedValueIR(namedValueIR))*
542:   -- if namedExpressionList
543:       = $unflatten_namedExpressionList(namedExpression*)
```

<a id="lift-prefixednameir-as-prefixednontypename"></a>

## $lift_prefixedNameIR_as_prefixedNonTypeName

**Tool result:** MAYBE. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The _BARE clause lifts the name directly; the dotted clause wraps its unique non-type-name lift as _ID`.`name. Prefix constructors differ, so these outputs do not compete.

**Dependencies/domain:** prefix constructors disjoint; deterministic non-type name lift.

**Closed-call reduction review:** On a fixed closed finite IR input, any applicable clause performs a finite constructor lift; its named list/name helpers reduce through disjoint cases or strict-tail folds to one normal form. A failed premise leaves no competing root reduct, so all available closed-call reductions join.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:44, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:46.

```spectec
44: def $lift_prefixedNameIR_as_prefixedNonTypeName(_BARE nameIR)
45:   = $lift_nameIR_as_nonTypeName(nameIR)
46: def $lift_prefixedNameIR_as_prefixedNonTypeName('.' nameIR)
47:   = _ID '.' nonTypeName
48:   -- if nonTypeName = $lift_nameIR_as_nonTypeName(nameIR)
```

<a id="lift-prefixednameir-as-prefixedtypename"></a>

## $lift_prefixedNameIR_as_prefixedTypeName

**Tool result:** MAYBE. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** Bare names delegate to the _TID type-name lift; dotted names add one _TID dot prefix. Prefix constructors are disjoint.

**Dependencies/domain:** prefix constructors disjoint; deterministic type-name lift.

**Closed-call reduction review:** On a fixed closed finite IR input, any applicable clause performs a finite constructor lift; its named list/name helpers reduce through disjoint cases or strict-tail folds to one normal form. A failed premise leaves no competing root reduct, so all available closed-call reductions join.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:68, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:70.

```spectec
68: def $lift_prefixedNameIR_as_prefixedTypeName(_BARE nameIR)
69:   = $lift_nameIR_as_typeName(nameIR)
70: def $lift_prefixedNameIR_as_prefixedTypeName('.' nameIR)
71:   = _TID '.' typeName
72:   -- if typeName = $lift_nameIR_as_typeName(nameIR)
```

<a id="lift-referenceexpressionir"></a>

## $lift_referenceExpressionIR

**Tool result:** MAYBE. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** Bare `this` takes the THIS clause; the other bare-name clause requires nameIR ≠ `this`; a dotted name takes the third clause. The explicit equality and inequality guards exclude the only potential overlap.

**Dependencies/domain:** decidable name equality; deterministic non-type-name lift.

**Closed-call reduction review:** Bare `this`, other bare text, and dotted text are separated by prefix constructors and complementary name equality guards. The selected name lift normalizes in one step, yielding one closed normal form.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:572, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:574, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:577.

```spectec
572: def $lift_referenceExpressionIR(_BARE nameIR) = THIS
573:   -- if nameIR = "this"
574: def $lift_referenceExpressionIR(_BARE nameIR) = nonTypeName
575:   -- if nameIR =/= "this"
576:   -- if nonTypeName = $lift_nameIR_as_nonTypeName(nameIR)
577: def $lift_referenceExpressionIR('.' nameIR) = _ID '.' nonTypeName
578:   -- if nonTypeName = $lift_nameIR_as_nonTypeName(nameIR)
```

<a id="lift-tableentrypriorityir"></a>

## $lift_tableEntryPriorityIR

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole source pattern extracts or reproduces the PRIORITY assignment and trailing colon; no second clause for this symbol can produce a competing result from the same constructor.

**Dependencies/domain:** well-sorted input constructor.

**Closed-call reduction review:** On a fixed closed finite IR input, any applicable clause performs a finite constructor lift; its named list/name helpers reduce through disjoint cases or strict-tail folds to one normal form. A failed premise leaves no competing root reduct, so all available closed-call reductions join.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2502.

```spectec
2502: def $lift_tableEntryPriorityIR(
2503:     PRIORITY '=' integerLiteral ':')
2504:   = PRIORITY '=' integerLiteral ':'
```

<a id="lift-typeparameterir"></a>

## $lift_typeParameterIR

**Tool result:** MAYBE. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The only clause converts a typeId to its unique lifted type name.

**Dependencies/domain:** deterministic $lift_nameIR_as_typeName.

**Closed-call reduction review:** On a fixed closed finite IR input, any applicable clause performs a finite constructor lift; its named list/name helpers reduce through disjoint cases or strict-tail folds to one normal form. A failed premise leaves no competing root reduct, so all available closed-call reductions join.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:314.

```spectec
314: def $lift_typeParameterIR(typeId) = typeName
315:   -- if typeName = $lift_nameIR_as_typeName(typeId)
```

<a id="lift-typeparameterlistir"></a>

## $lift_typeParameterListIR

**Tool result:** MAYBE. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** Each type parameter is lifted in order and the empty/nonempty option list is unflattened once. The element lift and list split are single-valued for finite lists.

**Dependencies/domain:** finite list; deterministic type-parameter lift and unflatten.

**Closed-call reduction review:** On a fixed closed finite IR input, any applicable clause performs a finite constructor lift; its named list/name helpers reduce through disjoint cases or strict-tail folds to one normal form. A failed premise leaves no competing root reduct, so all available closed-call reductions join.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:344.

```spectec
344: def $lift_typeParameterListIR(typeParameterIR*)
345:   = typeParameterListOpt
346:   -- if (typeParameter = $lift_typeParameterIR(typeParameterIR))*
347:   -- if typeParameterListOpt
348:       = $unflatten_typeParameterListOpt(typeParameter*)
```

<a id="lift-value"></a>

## $lift_value

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole debug clause maps every value to eps. It is information-losing but single-valued: no value has a second source output here.

**Dependencies/domain:** well-sorted value input.

**Closed-call reduction review:** On a fixed closed finite IR input, any applicable clause performs a finite constructor lift; its named list/name helpers reduce through disjoint cases or strict-tail folds to one normal form. A failed premise leaves no competing root reduct, so all available closed-call reductions join.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:132.

```spectec
132: def $lift_value(value) = eps
133:   -- debug value
```

<a id="match-switchlabelir-general"></a>

## $match_switchLabelIR_general

**Tool result:** YES. **Review verdict:** UNKNOWN. **Classification:** unresolved.

**Definition and overlap check:** DEFAULT matches true. A non-DEFAULT label uses $bin_eq; the inequality guard prevents that second clause on DEFAULT. Boolean equality is deterministic on comparable values.

**Dependencies/domain:** decidable DEFAULT inequality; deterministic $bin_eq on comparable value pairs.

**Closed-call reduction review:** The selected clause invokes $bin_eq. Its broader closed-call normalization and joinability proof is unresolved in the cross-batch review, so a unique successful result conditional on that helper cannot certify this call as confluent.

**Source:** spectec/specs/p4/8-dynamic/8.06-eval-statement.spectec:857, spectec/specs/p4/8-dynamic/8.06-eval-statement.spectec:858, spectec/specs/p4/3-operations/3-operations.spectec:390.

```spectec
857: def $match_switchLabelIR_general(value, DEFAULT) = true
858: def $match_switchLabelIR_general(value_a, value_b) = $bin_eq(value_a, value_b)
859:   -- if value_b =/= DEFAULT
```

<a id="merge-frames"></a>

## $merge_frames

**Tool result:** YES. **Review verdict:** UNKNOWN. **Classification:** unresolved.

**Definition and overlap check:** The one equation enumerates the second frame’s key/value pairs in lockstep and folds them into the first map. A finite functional frame and deterministic latest-wins insertion give one merged frame.

**Dependencies/domain:** finite functional frames; equal-length extracted key/value lists; deterministic $adds_map.

**Closed-call reduction review:** The earlier proof uses the interpreter’s functional-map contract. The declared raw source type is a set of key/value pairs (`spectec/specs/p4/0-aux/0.0-stdlib.spectec:253`), and a unique-key invariant or a closed-call joinability proof for every raw typed map was not established; this requested confluence verdict is therefore unresolved.

**Source:** spectec/specs/p4/7-instantiation/7.07-inst-declaration.spectec:32, spectec/targets/p4/builtins/maps.ml:76.

```spectec
32: def $merge_frames(frame, `{ (id ':' value)* `})
33:   = $adds_map<id, value>(frame, id*, value*)
```

<a id="name"></a>

## $name

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The _ID and _TID text forms and eight keyword constructors are distinct source shapes. Each clause returns the contained text or one fixed keyword spelling; no shape has two different results.

**Dependencies/domain:** disjoint name constructors.

**Closed-call reduction review:** For a closed ground constructor, the guards and constructor tests finish, select a unique clause, and yield a value without unbounded helper recursion. Any possible source-call peak joins at that value.

**Source:** spectec/specs/p4/2-static-runtime/2.0-domain.spectec:17, spectec/specs/p4/2-static-runtime/2.0-domain.spectec:18, spectec/specs/p4/2-static-runtime/2.0-domain.spectec:19, spectec/specs/p4/2-static-runtime/2.0-domain.spectec:20, spectec/specs/p4/2-static-runtime/2.0-domain.spectec:21, spectec/specs/p4/2-static-runtime/2.0-domain.spectec:22, spectec/specs/p4/2-static-runtime/2.0-domain.spectec:23, spectec/specs/p4/2-static-runtime/2.0-domain.spectec:24, spectec/specs/p4/2-static-runtime/2.0-domain.spectec:25, spectec/specs/p4/2-static-runtime/2.0-domain.spectec:26.

```spectec
17: def $name(_ID text) = text
18: def $name(_TID text) = text
19: def $name(APPLY) = "apply"
20: def $name(KEY) = "key"
21: def $name(ACTIONS) = "actions"
22: def $name(STATE) = "state"
23: def $name(ENTRIES) = "entries"
24: def $name(TYPE) = "type"
25: def $name(PRIORITY) = "priority"
26: def $name(LIST) = "list"
```

<a id="objectid-ends-with"></a>

## $objectId_ends_with

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** For a nonempty identifier path, reversing the list fixes its last element; the true clause applies only if that element equals nameIR. The false `otherwise` clause covers all other paths, including empty ones.

**Dependencies/domain:** finite objectId list; deterministic $rev_; ordered otherwise semantics.

**Closed-call reduction review:** Finite list reversal is implemented by List.rev and by a strict-tail accumulator; the subsequent test or Boolean scan is finite and has disjoint cases. Every reduction of this closed call reaches the same Boolean normal form.

**Source:** spectec/specs/p4/2-static-runtime/2.0-domain.spectec:97, spectec/specs/p4/2-static-runtime/2.0-domain.spectec:99, spectec/specs/p4/0-aux/0.0-stdlib.spectec:190.

```spectec
97: def $objectId_ends_with(objectId, nameIR) = true
98:   -- if nameIR :: _ = $rev_<id>(objectId)
99: def $objectId_ends_with(objectId, nameIR) = false
100:   -- otherwise
```

<a id="parameterlistir-of-actiondef"></a>

## $parameterListIR_of_actionDef

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole source pattern extracts or reproduces the ACTION parameterListIR field; no second clause for this symbol can produce a competing result from the same constructor.

**Dependencies/domain:** well-sorted input constructor.

**Closed-call reduction review:** For a closed ground constructor, the guards and constructor tests finish, select a unique clause, and yield a value without unbounded helper recursion. Any possible source-call peak joins at that value.

**Source:** spectec/specs/p4/6-dynamic-runtime/6.2.2-callable-def-aux.spectec:11.

```spectec
11: def $parameterListIR_of_actionDef(
12:     annotationList ACTION _ `( parameterListIR `) _)
13:   = parameterListIR
```

<a id="parameterlistir-of-constructortypedefir"></a>

## $parameterListIR_of_constructorTypeDefIR

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole source pattern extracts or reproduces the CONSTRUCTOR constructorParameterIR sequence; no second clause for this symbol can produce a competing result from the same constructor.

**Dependencies/domain:** well-sorted input constructor.

**Closed-call reduction review:** For a closed ground constructor, the guards and constructor tests finish, select a unique clause, and yield a value without unbounded helper recursion. Any possible source-call peak joins at that value.

**Source:** spectec/specs/p4/2-static-runtime/2.4.3-type-constructor-def-aux.spectec:9.

```spectec
9: def $parameterListIR_of_constructorTypeDefIR(
10:     CONSTRUCTOR `< _ ',' _ `> `( constructorParameterIR* `) ':' _)
11:   = constructorParameterIR*
```

<a id="parameterlistir-of-controlapplymethoddef"></a>

## $parameterListIR_of_controlApplyMethodDef

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole source pattern extracts or reproduces the CONTROL_APPLY parameterListIR field; no second clause for this symbol can produce a competing result from the same constructor.

**Dependencies/domain:** well-sorted input constructor.

**Closed-call reduction review:** For a closed ground constructor, the guards and constructor tests finish, select a unique clause, and yield a value without unbounded helper recursion. Any possible source-call peak joins at that value.

**Source:** spectec/specs/p4/6-dynamic-runtime/6.2.2-callable-def-aux.spectec:62.

```spectec
62: def $parameterListIR_of_controlApplyMethodDef(
63:     CONTROL_APPLY `( parameterListIR `) `{ _ ';' _ ';' _ `})
64:   = parameterListIR
```

<a id="parameterlistir-of-definedfunctiondef"></a>

## $parameterListIR_of_definedFunctionDef

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole source pattern extracts or reproduces the FUNCTION parameterListIR field; no second clause for this symbol can produce a competing result from the same constructor.

**Dependencies/domain:** well-sorted input constructor.

**Closed-call reduction review:** For a closed ground constructor, the guards and constructor tests finish, select a unique clause, and yield a value without unbounded helper recursion. Any possible source-call peak joins at that value.

**Source:** spectec/specs/p4/6-dynamic-runtime/6.2.2-callable-def-aux.spectec:25.

```spectec
25: def $parameterListIR_of_definedFunctionDef(
26:     FUNCTION _ `< _ `> `( parameterListIR `) _)
27:   = parameterListIR
```

<a id="parameterlistir-of-externfunctiondef"></a>

## $parameterListIR_of_externFunctionDef

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole source pattern extracts or reproduces the EXTERN_FUNCTION parameterListIR field; no second clause for this symbol can produce a competing result from the same constructor.

**Dependencies/domain:** well-sorted input constructor.

**Closed-call reduction review:** For a closed ground constructor, the guards and constructor tests finish, select a unique clause, and yield a value without unbounded helper recursion. Any possible source-call peak joins at that value.

**Source:** spectec/specs/p4/6-dynamic-runtime/6.2.2-callable-def-aux.spectec:31.

```spectec
31: def $parameterListIR_of_externFunctionDef(
32:     EXTERN_FUNCTION _ `< _ `> `( parameterListIR `))
33:   = parameterListIR
```

<a id="parameterlistir-of-externmethoddef"></a>

## $parameterListIR_of_externMethodDef

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole source pattern extracts or reproduces the EXTERN_METHOD parameterListIR field; no second clause for this symbol can produce a competing result from the same constructor.

**Dependencies/domain:** well-sorted input constructor.

**Closed-call reduction review:** For a closed ground constructor, the guards and constructor tests finish, select a unique clause, and yield a value without unbounded helper recursion. Any possible source-call peak joins at that value.

**Source:** spectec/specs/p4/6-dynamic-runtime/6.2.2-callable-def-aux.spectec:50.

```spectec
50: def $parameterListIR_of_externMethodDef(
51:     EXTERN_METHOD _ `< _ `> `( parameterListIR `) _)
52:   = parameterListIR
```

<a id="parameterlistir-of-parserapplymethoddef"></a>

## $parameterListIR_of_parserApplyMethodDef

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole source pattern extracts or reproduces the PARSER_APPLY parameterListIR field; no second clause for this symbol can produce a competing result from the same constructor.

**Dependencies/domain:** well-sorted input constructor.

**Closed-call reduction review:** For a closed ground constructor, the guards and constructor tests finish, select a unique clause, and yield a value without unbounded helper recursion. Any possible source-call peak joins at that value.

**Source:** spectec/specs/p4/6-dynamic-runtime/6.2.2-callable-def-aux.spectec:56.

```spectec
56: def $parameterListIR_of_parserApplyMethodDef(
57:     PARSER_APPLY `( parameterListIR `) `{ _ ';' _ `})
58:   = parameterListIR
```

<a id="parameterlistir-of-tableapplymethoddef"></a>

## $parameterListIR_of_tableApplyMethodDef

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole source pattern extracts or reproduces the TABLE_APPLY empty parameter sequence; no second clause for this symbol can produce a competing result from the same constructor.

**Dependencies/domain:** well-sorted input constructor.

**Closed-call reduction review:** For a closed ground constructor, the guards and constructor tests finish, select a unique clause, and yield a value without unbounded helper recursion. Any possible source-call peak joins at that value.

**Source:** spectec/specs/p4/6-dynamic-runtime/6.2.2-callable-def-aux.spectec:68.

```spectec
68: def $parameterListIR_of_tableApplyMethodDef(TABLE_APPLY `{ _ `})
69:   = eps
```

<a id="tablecustomname"></a>

## $tableCustomName

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The _ID and _TID forms and four table-keyword constructors are disjoint. A given table custom name therefore determines one text spelling.

**Dependencies/domain:** disjoint tableCustomName constructors.

**Closed-call reduction review:** For a closed ground constructor, the guards and constructor tests finish, select a unique clause, and yield a value without unbounded helper recursion. Any possible source-call peak joins at that value.

**Source:** spectec/specs/p4/2-static-runtime/2.0-domain.spectec:30, spectec/specs/p4/2-static-runtime/2.0-domain.spectec:31, spectec/specs/p4/2-static-runtime/2.0-domain.spectec:32, spectec/specs/p4/2-static-runtime/2.0-domain.spectec:33, spectec/specs/p4/2-static-runtime/2.0-domain.spectec:34, spectec/specs/p4/2-static-runtime/2.0-domain.spectec:35.

```spectec
30: def $tableCustomName(_ID text) = text
31: def $tableCustomName(_TID text) = text
32: def $tableCustomName(APPLY) = "apply"
33: def $tableCustomName(STATE) = "state"
34: def $tableCustomName(TYPE) = "type"
35: def $tableCustomName(PRIORITY) = "priority"
```

<a id="type-of-externmethodprototypeir"></a>

## $type_of_externMethodPrototypeIR

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** Ordinary and ABSTRACT extern-method prototypes are different constructor forms. Each clause copies the captured return type, name, type parameters and parameters into the corresponding EXTERN_METHOD type definition.

**Dependencies/domain:** ABSTRACT constructor distinct.

**Closed-call reduction review:** For a fixed closed well-sorted input with a feasible premise, the cited disjoint cases or sole clause select a finite right-hand side; listed pure helpers reduce on smaller finite arguments or direct projections to one normal form. An infeasible premise yields no competing root reduct.

**Source:** spectec/specs/p4/5-typing/5.04-typing-relation.spectec:202, spectec/specs/p4/5-typing/5.04-typing-relation.spectec:211.

```spectec
202: def $type_of_externMethodPrototypeIR(
203:     _ (typeIR_ret nameIR
204:       `< typeParameterListIR_expl ',' typeParameterListIR_impl `>
205:       `( parameterIR* `)) ';')
206:   = externMethodTypeDefIR
207:   -- if externMethodTypeDefIR
208:       = EXTERN_METHOD nameIR
209:           `< typeParameterListIR_expl ',' typeParameterListIR_impl `>
210:           `( parameterIR* `) ':' typeIR_ret
211: def $type_of_externMethodPrototypeIR(
212:     _ ABSTRACT (typeIR_ret nameIR
213:       `< typeParameterListIR_expl ',' typeParameterListIR_impl `>
214:       `( parameterIR* `)) ';')
215:   = externMethodTypeDefIR
216:   -- if externMethodTypeDefIR
217:       = EXTERN_METHOD ABSTRACT nameIR
218:           `< typeParameterListIR_expl ',' typeParameterListIR_impl `>
219:           `( parameterIR* `) ':' typeIR_ret
```

<a id="unflatten-argumentlist"></a>

## $unflatten_argumentList

**Tool result:** MAYBE. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** An empty argument sequence maps to _EMPTY; a cons sequence enters the argumentList accumulator. The two input shapes are disjoint, and the accumulator appends each head by adjacency in fixed order.

**Dependencies/domain:** finite ordered argument list; deterministic unflatten_argumentList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1119, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1120.

```spectec
1119: def $unflatten_argumentList(eps) = _EMPTY
1120: def $unflatten_argumentList(argument_h :: argument_t*)
1121:   = $unflatten_argumentListNonEmpty(argument_h :: argument_t*)
```

<a id="unflatten-argumentlistnonempty"></a>

## $unflatten_argumentListNonEmpty

**Tool result:** MAYBE. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The head/tail pattern (or premise) decomposes the argument list, so only nonempty inputs succeed. That head seeds the argumentListNonEmpty accumulator, which appends each later element by adjacency in fixed order.

**Dependencies/domain:** nonempty finite ordered argument list; deterministic argumentListNonEmpty accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1123.

```spectec
1123: def $unflatten_argumentListNonEmpty(argument*)
1124:   = $unflatten_argumentListNonEmpty'(argument_h, argument_t*)
1125:   -- if argument_h :: argument_t* = argument*
```

<a id="unflatten-argumentlistnonempty-prime"></a>

## $unflatten_argumentListNonEmpty_prime

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The argumentListNonEmpty accumulator returns unchanged on eps; on a cons with argument head it appends that uniquely given head with a comma and recurses on the shorter tail. Empty and cons tails are disjoint, giving one result by finite-list induction.

**Dependencies/domain:** finite ordered argument list; well-formed argumentListNonEmpty accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1126, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1128.

```spectec
1126: def $unflatten_argumentListNonEmpty'(argumentListNonEmpty, eps)
1127:   = argumentListNonEmpty
1128: def $unflatten_argumentListNonEmpty'(
1129:     argumentListNonEmpty, argument_h :: argument_t*)
1130:   = $unflatten_argumentListNonEmpty'(
1131:       argumentListNonEmpty ',' argument_h, argument_t*)
```

<a id="unflatten-blockelementstatementlist"></a>

## $unflatten_blockElementStatementList

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole wrapper seeds the blockElementStatementList accumulator with _EMPTY and the given finite ordered blockElementStatement list. Its empty/cons recursion appends each element by adjacency once, fixing the result.

**Dependencies/domain:** finite ordered blockElementStatement list; deterministic blockElementStatementList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1290.

```spectec
1290: def $unflatten_blockElementStatementList(blockElementStatement*)
1291:   = $unflatten_blockElementStatementList'(
1292:       _EMPTY, blockElementStatement*)
```

<a id="unflatten-blockelementstatementlist-prime"></a>

## $unflatten_blockElementStatementList_prime

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The blockElementStatementList accumulator returns unchanged on eps; on a cons with blockElementStatement head it appends that uniquely given head by adjacency and recurses on the shorter tail. Empty and cons tails are disjoint, giving one result by finite-list induction.

**Dependencies/domain:** finite ordered blockElementStatement list; well-formed blockElementStatementList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1293, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1296.

```spectec
1293: def $unflatten_blockElementStatementList'(
1294:     blockElementStatementList, eps)
1295:   = blockElementStatementList
1296: def $unflatten_blockElementStatementList'(
1297:     blockElementStatementList,
1298:     blockElementStatement_h :: blockElementStatement_t*)
1299:   = $unflatten_blockElementStatementList'(
1300:       blockElementStatementList blockElementStatement_h, blockElementStatement_t*)
```

<a id="unflatten-controllocaldeclarationlist"></a>

## $unflatten_controlLocalDeclarationList

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole wrapper seeds the controlLocalDeclarationList accumulator with _EMPTY and the given finite ordered controlLocalDeclaration list. Its empty/cons recursion appends each element by adjacency once, fixing the result.

**Dependencies/domain:** finite ordered controlLocalDeclaration list; deterministic controlLocalDeclarationList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2747.

```spectec
2747: def $unflatten_controlLocalDeclarationList(
2748:     controlLocalDeclaration*)
2749:   = $unflatten_controlLocalDeclarationList'(
2750:       _EMPTY, controlLocalDeclaration*)
```

<a id="unflatten-controllocaldeclarationlist-prime"></a>

## $unflatten_controlLocalDeclarationList_prime

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The controlLocalDeclarationList accumulator returns unchanged on eps; on a cons with controlLocalDeclaration head it appends that uniquely given head by adjacency and recurses on the shorter tail. Empty and cons tails are disjoint, giving one result by finite-list induction.

**Dependencies/domain:** finite ordered controlLocalDeclaration list; well-formed controlLocalDeclarationList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2751, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2754.

```spectec
2751: def $unflatten_controlLocalDeclarationList'(
2752:     controlLocalDeclarationList, eps)
2753:   = controlLocalDeclarationList
2754: def $unflatten_controlLocalDeclarationList'(
2755:     controlLocalDeclarationList,
2756:     controlLocalDeclaration_h :: controlLocalDeclaration_t*)
2757:   = $unflatten_controlLocalDeclarationList'(
2758:       controlLocalDeclarationList controlLocalDeclaration_h,
2759:       controlLocalDeclaration_t*)
```

<a id="unflatten-expressionlist"></a>

## $unflatten_expressionList

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** An empty expression sequence maps to _EMPTY; a cons sequence enters the expressionList accumulator. The two input shapes are disjoint, and the accumulator appends each head by adjacency in fixed order.

**Dependencies/domain:** finite ordered expression list; deterministic unflatten_expressionList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:903, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:904.

```spectec
903: def $unflatten_expressionList(eps) = _EMPTY
904: def $unflatten_expressionList(expression_h :: expression_t*)
905:   = $unflatten_expressionList'(expression_h, expression_t*)
```

<a id="unflatten-expressionlist-prime"></a>

## $unflatten_expressionList_prime

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The expressionList accumulator returns unchanged on eps; on a cons with expression head it appends that uniquely given head with a comma and recurses on the shorter tail. Empty and cons tails are disjoint, giving one result by finite-list induction.

**Dependencies/domain:** finite ordered expression list; well-formed expressionList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:906, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:907.

```spectec
906: def $unflatten_expressionList'(expressionList, eps) = expressionList
907: def $unflatten_expressionList'(expressionList, expression_h :: expression_t*)
908:   = $unflatten_expressionList'(
909:       expressionList ',' expression_h, expression_t*)
```

<a id="unflatten-externconstructorormethodprototypelist"></a>

## $unflatten_externConstructorOrMethodPrototypeList

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole wrapper seeds the externConstructorOrMethodPrototypeList accumulator with _EMPTY and the given finite ordered externConstructorOrMethodPrototype list. Its empty/cons recursion appends each element by adjacency once, fixing the result.

**Dependencies/domain:** finite ordered externConstructorOrMethodPrototype list; deterministic externConstructorOrMethodPrototypeList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1979.

```spectec
1979: def $unflatten_externConstructorOrMethodPrototypeList(
1980:     externConstructorOrMethodPrototype*)
1981:   = $unflatten_externConstructorOrMethodPrototypeList'(
1982:       _EMPTY, externConstructorOrMethodPrototype*)
```

<a id="unflatten-externconstructorormethodprototypelist-prime"></a>

## $unflatten_externConstructorOrMethodPrototypeList_prime

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The externConstructorOrMethodPrototypeList accumulator returns unchanged on eps; on a cons with externConstructorOrMethodPrototype head it appends that uniquely given head by adjacency and recurses on the shorter tail. Empty and cons tails are disjoint, giving one result by finite-list induction.

**Dependencies/domain:** finite ordered externConstructorOrMethodPrototype list; well-formed externConstructorOrMethodPrototypeList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1983, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1986.

```spectec
1983: def $unflatten_externConstructorOrMethodPrototypeList'(
1984:     externConstructorOrMethodPrototypeList, eps)
1985:   = externConstructorOrMethodPrototypeList
1986: def $unflatten_externConstructorOrMethodPrototypeList'(
1987:     externConstructorOrMethodPrototypeList,
1988:     externConstructorOrMethodPrototype_h :: externConstructorOrMethodPrototype_t*)
1989:   = $unflatten_externConstructorOrMethodPrototypeList'(
1990:       externConstructorOrMethodPrototypeList externConstructorOrMethodPrototype_h,
1991:       externConstructorOrMethodPrototype_t*)
```

<a id="unflatten-namelist"></a>

## $unflatten_nameList

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The head/tail pattern (or premise) decomposes the name list, so only nonempty inputs succeed. That head seeds the nameList accumulator, which appends each later element by adjacency in fixed order.

**Dependencies/domain:** nonempty finite ordered name list; deterministic nameList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:105.

```spectec
105: def $unflatten_nameList(name_h :: name_t*)
106:   = $unflatten_nameList'(name_h, name_t*)
```

<a id="unflatten-namelist-prime"></a>

## $unflatten_nameList_prime

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The nameList accumulator returns unchanged on eps; on a cons with name head it appends that uniquely given head with a comma and recurses on the shorter tail. Empty and cons tails are disjoint, giving one result by finite-list induction.

**Dependencies/domain:** finite ordered name list; well-formed nameList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:107, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:108.

```spectec
107: def $unflatten_nameList'(nameList, eps) = nameList
108: def $unflatten_nameList'(nameList, name_h :: name_t*)
109:   = $unflatten_nameList'(nameList ',' name_h, name_t*)
```

<a id="unflatten-namedexpressionlist"></a>

## $unflatten_namedExpressionList

**Tool result:** MAYBE. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The head/tail pattern (or premise) decomposes the namedExpression list, so only nonempty inputs succeed. That head seeds the namedExpressionList accumulator, which appends each later element by adjacency in fixed order.

**Dependencies/domain:** nonempty finite ordered namedExpression list; deterministic namedExpressionList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:505.

```spectec
505: def $unflatten_namedExpressionList(namedExpression*)
506:   = $unflatten_namedExpressionList'(
507:       namedExpression_h, namedExpression_t*)
508:   -- if namedExpression_h :: namedExpression_t* = namedExpression*
```

<a id="unflatten-namedexpressionlist-prime"></a>

## $unflatten_namedExpressionList_prime

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The namedExpressionList accumulator returns unchanged on eps; on a cons with namedExpression head it appends that uniquely given head with a comma and recurses on the shorter tail. Empty and cons tails are disjoint, giving one result by finite-list induction.

**Dependencies/domain:** finite ordered namedExpression list; well-formed namedExpressionList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:509, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:511.

```spectec
509: def $unflatten_namedExpressionList'(
510:     namedExpressionList, eps) = namedExpressionList
511: def $unflatten_namedExpressionList'(
512:     namedExpressionList, namedExpression_h :: namedExpression_t*)
513:   = $unflatten_namedExpressionList'(
514:       namedExpressionList ',' namedExpression_h, namedExpression_t*)
```

<a id="unflatten-nonemptyparameterlist"></a>

## $unflatten_nonEmptyParameterList

**Tool result:** MAYBE. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The head/tail pattern (or premise) decomposes the parameter list, so only nonempty inputs succeed. That head seeds the nonEmptyParameterList accumulator, which appends each later element by adjacency in fixed order.

**Dependencies/domain:** nonempty finite ordered parameter list; deterministic nonEmptyParameterList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:389.

```spectec
389: def $unflatten_nonEmptyParameterList(parameter*)
390:   = $unflatten_nonEmptyParameterList'(parameter_h, parameter_t*)
391:   -- if parameter_h :: parameter_t* = parameter*
```

<a id="unflatten-nonemptyparameterlist-prime"></a>

## $unflatten_nonEmptyParameterList_prime

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The nonEmptyParameterList accumulator returns unchanged on eps; on a cons with parameter head it appends that uniquely given head with a comma and recurses on the shorter tail. Empty and cons tails are disjoint, giving one result by finite-list induction.

**Dependencies/domain:** finite ordered parameter list; well-formed nonEmptyParameterList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:392, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:394.

```spectec
392: def $unflatten_nonEmptyParameterList'(nonEmptyParameterList, eps)
393:   = nonEmptyParameterList
394: def $unflatten_nonEmptyParameterList'(
395:     nonEmptyParameterList, parameter_h :: parameter_t*)
396:   = $unflatten_nonEmptyParameterList'(
397:       nonEmptyParameterList ',' parameter_h, parameter_t*)
```

<a id="unflatten-objectdeclarationlist"></a>

## $unflatten_objectDeclarationList

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole wrapper seeds the objectDeclarationList accumulator with _EMPTY and the given finite ordered objectDeclaration list. Its empty/cons recursion appends each element by adjacency once, fixing the result.

**Dependencies/domain:** finite ordered objectDeclaration list; deterministic objectDeclarationList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1662.

```spectec
1662: def $unflatten_objectDeclarationList(objectDeclaration*)
1663:   = $unflatten_objectDeclarationList'(
1664:       _EMPTY, objectDeclaration*)
```

<a id="unflatten-objectdeclarationlist-prime"></a>

## $unflatten_objectDeclarationList_prime

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The objectDeclarationList accumulator returns unchanged on eps; on a cons with objectDeclaration head it appends that uniquely given head by adjacency and recurses on the shorter tail. Empty and cons tails are disjoint, giving one result by finite-list induction.

**Dependencies/domain:** finite ordered objectDeclaration list; well-formed objectDeclarationList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1665, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1667.

```spectec
1665: def $unflatten_objectDeclarationList'(objectDeclarationList, eps)
1666:   = objectDeclarationList
1667: def $unflatten_objectDeclarationList'(
1668:     objectDeclarationList,
1669:     objectDeclaration_h :: objectDeclaration_t*)
1670:   = $unflatten_objectDeclarationList'(
1671:       objectDeclarationList objectDeclaration_h, objectDeclaration_t*)
```

<a id="unflatten-p4program"></a>

## $unflatten_p4program

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole wrapper seeds the p4program accumulator with _EMPTY and the given finite ordered declaration list. Its empty/cons recursion appends each element by adjacency once, fixing the result.

**Dependencies/domain:** finite ordered declaration list; deterministic p4program accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2876.

```spectec
2876: def $unflatten_p4program(declaration*)
2877:   = $unflatten_p4program'(_EMPTY, declaration*)
```

<a id="unflatten-p4program-prime"></a>

## $unflatten_p4program_prime

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The p4program accumulator returns unchanged on eps; on a cons with declaration head it appends that uniquely given head by adjacency and recurses on the shorter tail. Empty and cons tails are disjoint, giving one result by finite-list induction.

**Dependencies/domain:** finite ordered declaration list; well-formed p4program accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2878, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2879.

```spectec
2878: def $unflatten_p4program'(p4program, eps) = p4program
2879: def $unflatten_p4program'(p4program, declaration_h :: declaration_t*)
2880:   = $unflatten_p4program'(p4program declaration_h, declaration_t*)
```

<a id="unflatten-parameterlist"></a>

## $unflatten_parameterList

**Tool result:** MAYBE. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** An empty parameter sequence maps to _EMPTY; a cons sequence enters the parameterList accumulator. The two input shapes are disjoint, and the accumulator appends each head by adjacency in fixed order.

**Dependencies/domain:** finite ordered parameter list; deterministic unflatten_parameterList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:385, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:386.

```spectec
385: def $unflatten_parameterList(eps) = _EMPTY
386: def $unflatten_parameterList(parameter_h :: parameter_t*)
387:   = $unflatten_nonEmptyParameterList(parameter_h :: parameter_t*)
```

<a id="unflatten-parserblockelementstatementlist"></a>

## $unflatten_parserBlockElementStatementList

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole wrapper seeds the parserBlockElementStatementList accumulator with _EMPTY and the given finite ordered parserBlockElementStatement list. Its empty/cons recursion appends each element by adjacency once, fixing the result.

**Dependencies/domain:** finite ordered parserBlockElementStatement list; deterministic parserBlockElementStatementList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2191.

```spectec
2191: def $unflatten_parserBlockElementStatementList(parserBlockElementStatement*)
2192:   = $unflatten_parserBlockElementStatementList'(
2193:       _EMPTY, parserBlockElementStatement*)
```

<a id="unflatten-parserblockelementstatementlist-prime"></a>

## $unflatten_parserBlockElementStatementList_prime

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The parserBlockElementStatementList accumulator returns unchanged on eps; on a cons with parserBlockElementStatement head it appends that uniquely given head by adjacency and recurses on the shorter tail. Empty and cons tails are disjoint, giving one result by finite-list induction.

**Dependencies/domain:** finite ordered parserBlockElementStatement list; well-formed parserBlockElementStatementList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2194, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2197.

```spectec
2194: def $unflatten_parserBlockElementStatementList'(
2195:     parserBlockElementStatementList, eps)
2196:   = parserBlockElementStatementList
2197: def $unflatten_parserBlockElementStatementList'(
2198:     parserBlockElementStatementList,
2199:     parserBlockElementStatement_h :: parserBlockElementStatement_t*)
2200:   = $unflatten_parserBlockElementStatementList'(
2201:       parserBlockElementStatementList parserBlockElementStatement_h,
2202:       parserBlockElementStatement_t*)
```

<a id="unflatten-parserlocaldeclarationlist"></a>

## $unflatten_parserLocalDeclarationList

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole wrapper seeds the parserLocalDeclarationList accumulator with _EMPTY and the given finite ordered parserLocalDeclaration list. Its empty/cons recursion appends each element by adjacency once, fixing the result.

**Dependencies/domain:** finite ordered parserLocalDeclaration list; deterministic parserLocalDeclarationList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2328.

```spectec
2328: def $unflatten_parserLocalDeclarationList(parserLocalDeclaration*)
2329:   = $unflatten_parserLocalDeclarationList'(
2330:       _EMPTY, parserLocalDeclaration*)
```

<a id="unflatten-parserlocaldeclarationlist-prime"></a>

## $unflatten_parserLocalDeclarationList_prime

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The parserLocalDeclarationList accumulator returns unchanged on eps; on a cons with parserLocalDeclaration head it appends that uniquely given head by adjacency and recurses on the shorter tail. Empty and cons tails are disjoint, giving one result by finite-list induction.

**Dependencies/domain:** finite ordered parserLocalDeclaration list; well-formed parserLocalDeclarationList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2331, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2333.

```spectec
2331: def $unflatten_parserLocalDeclarationList'(parserLocalDeclarationList, eps)
2332:   = parserLocalDeclarationList
2333: def $unflatten_parserLocalDeclarationList'(
2334:     parserLocalDeclarationList,
2335:     parserLocalDeclaration_h :: parserLocalDeclaration_t*)
2336:   = $unflatten_parserLocalDeclarationList'(
2337:       parserLocalDeclarationList parserLocalDeclaration_h,
2338:       parserLocalDeclaration_t*)
```

<a id="unflatten-parserstatelist"></a>

## $unflatten_parserStateList

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The head/tail pattern (or premise) decomposes the parserState list, so only nonempty inputs succeed. That head seeds the parserStateList accumulator, which appends each later element by adjacency in fixed order.

**Dependencies/domain:** nonempty finite ordered parserState list; deterministic parserStateList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2284.

```spectec
2284: def $unflatten_parserStateList(parserState_h :: parserState_t*)
2285:   = $unflatten_parserStateList'(parserState_h, parserState_t*)
```

<a id="unflatten-parserstatelist-prime"></a>

## $unflatten_parserStateList_prime

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The parserStateList accumulator returns unchanged on eps; on a cons with parserState head it appends that uniquely given head by adjacency and recurses on the shorter tail. Empty and cons tails are disjoint, giving one result by finite-list induction.

**Dependencies/domain:** finite ordered parserState list; well-formed parserStateList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2286, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2288.

```spectec
2286: def $unflatten_parserStateList'(parserStateList, eps)
2287:   = parserStateList
2288: def $unflatten_parserStateList'(
2289:     parserStateList, parserState_h :: parserState_t*)
2290:   = $unflatten_parserStateList'(
2291:       parserStateList parserState_h, parserState_t*)
```

<a id="unflatten-realtypeargumentlist"></a>

## $unflatten_realTypeArgumentList

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The head/tail pattern (or premise) decomposes the realTypeArgument list, so only nonempty inputs succeed. That head seeds the realTypeArgumentList accumulator, which appends each later element by adjacency in fixed order.

**Dependencies/domain:** nonempty finite ordered realTypeArgument list; deterministic realTypeArgumentList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1067.

```spectec
1067: def $unflatten_realTypeArgumentList(
1068:     realTypeArgument_h :: realTypeArgument_t*)
1069:   = $unflatten_realTypeArgumentList'(
1070:       realTypeArgument_h, realTypeArgument_t*)
```

<a id="unflatten-realtypeargumentlist-prime"></a>

## $unflatten_realTypeArgumentList_prime

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The realTypeArgumentList accumulator returns unchanged on eps; on a cons with realTypeArgument head it appends that uniquely given head with a comma and recurses on the shorter tail. Empty and cons tails are disjoint, giving one result by finite-list induction.

**Dependencies/domain:** finite ordered realTypeArgument list; well-formed realTypeArgumentList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1071, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1073.

```spectec
1071: def $unflatten_realTypeArgumentList'(realTypeArgumentList, eps)
1072:   = realTypeArgumentList
1073: def $unflatten_realTypeArgumentList'(
1074:     realTypeArgumentList, realTypeArgument_h :: realTypeArgument_t*)
1075:   = $unflatten_realTypeArgumentList'(
1076:       realTypeArgumentList ',' realTypeArgument_h, realTypeArgument_t*)
```

<a id="unflatten-selectcaselist"></a>

## $unflatten_selectCaseList

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole wrapper seeds the selectCaseList accumulator with _EMPTY and the given finite ordered selectCase list. Its empty/cons recursion appends each element by adjacency once, fixing the result.

**Dependencies/domain:** finite ordered selectCase list; deterministic selectCaseList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2059.

```spectec
2059: def $unflatten_selectCaseList(selectCase*)
2060:   = $unflatten_selectCaseList'(_EMPTY, selectCase*)
```

<a id="unflatten-selectcaselist-prime"></a>

## $unflatten_selectCaseList_prime

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The selectCaseList accumulator returns unchanged on eps; on a cons with selectCase head it appends that uniquely given head by adjacency and recurses on the shorter tail. Empty and cons tails are disjoint, giving one result by finite-list induction.

**Dependencies/domain:** finite ordered selectCase list; well-formed selectCaseList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2061, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2063.

```spectec
2061: def $unflatten_selectCaseList'(selectCaseList, eps)
2062:   = selectCaseList
2063: def $unflatten_selectCaseList'(
2064:     selectCaseList, selectCase_h :: selectCase_t*)
2065:   = $unflatten_selectCaseList'(
2066:       selectCaseList selectCase_h, selectCase_t*)
```

<a id="unflatten-simplekeysetexpressionlist"></a>

## $unflatten_simpleKeysetExpressionList

**Tool result:** MAYBE. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The head/tail pattern (or premise) decomposes the simpleKeysetExpression list, so only nonempty inputs succeed. That head seeds the simpleKeysetExpressionList accumulator, which appends each later element by adjacency in fixed order.

**Dependencies/domain:** nonempty finite ordered simpleKeysetExpression list; deterministic simpleKeysetExpressionList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:961.

```spectec
961: def $unflatten_simpleKeysetExpressionList(simpleKeysetExpression*)
962:   = $unflatten_simpleKeysetExpressionList'(
963:       simpleKeysetExpression_h, simpleKeysetExpression_t*)
964:   -- if simpleKeysetExpression_h :: simpleKeysetExpression_t*
965:       = simpleKeysetExpression*
```

<a id="unflatten-simplekeysetexpressionlist-prime"></a>

## $unflatten_simpleKeysetExpressionList_prime

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The simpleKeysetExpressionList accumulator returns unchanged on eps; on a cons with simpleKeysetExpression head it appends that uniquely given head with a comma and recurses on the shorter tail. Empty and cons tails are disjoint, giving one result by finite-list induction.

**Dependencies/domain:** finite ordered simpleKeysetExpression list; well-formed simpleKeysetExpressionList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:966, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:968.

```spectec
966: def $unflatten_simpleKeysetExpressionList'(simpleKeysetExpressionList, eps)
967:   = simpleKeysetExpressionList
968: def $unflatten_simpleKeysetExpressionList'(
969:     simpleKeysetExpressionList, simpleKeysetExpression_h :: simpleKeysetExpression_t*)
970:   = $unflatten_simpleKeysetExpressionList'(
971:       simpleKeysetExpressionList ',' simpleKeysetExpression_h,
972:       simpleKeysetExpression_t*)
```

<a id="unflatten-switchcaselist"></a>

## $unflatten_switchCaseList

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole wrapper seeds the switchCaseList accumulator with _EMPTY and the given finite ordered switchCase list. Its empty/cons recursion appends each element by adjacency once, fixing the result.

**Dependencies/domain:** finite ordered switchCase list; deterministic switchCaseList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1391.

```spectec
1391: def $unflatten_switchCaseList(switchCase*)
1392:   = $unflatten_switchCaseList'(_EMPTY, switchCase*)
```

<a id="unflatten-switchcaselist-prime"></a>

## $unflatten_switchCaseList_prime

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The switchCaseList accumulator returns unchanged on eps; on a cons with switchCase head it appends that uniquely given head by adjacency and recurses on the shorter tail. Empty and cons tails are disjoint, giving one result by finite-list induction.

**Dependencies/domain:** finite ordered switchCase list; well-formed switchCaseList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1393, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1395.

```spectec
1393: def $unflatten_switchCaseList'(switchCaseList, eps)
1394:   = switchCaseList
1395: def $unflatten_switchCaseList'(
1396:     switchCaseList, switchCase_h :: switchCase_t*)
1397:   = $unflatten_switchCaseList'(
1398:       switchCaseList switchCase_h, switchCase_t*)
```

<a id="unflatten-tableactionlist"></a>

## $unflatten_tableActionList

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole wrapper seeds the tableActionList accumulator with _EMPTY and the given finite ordered tableAction list. Its empty/cons recursion appends each element by adjacency once, fixing the result.

**Dependencies/domain:** finite ordered tableAction list; deterministic tableActionList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2478.

```spectec
2478: def $unflatten_tableActionList(tableAction*)
2479:   = $unflatten_tableActionList'(_EMPTY, tableAction*)
```

<a id="unflatten-tableactionlist-prime"></a>

## $unflatten_tableActionList_prime

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The tableActionList accumulator returns unchanged on eps; on a cons with tableAction head it appends that uniquely given head by adjacency and recurses on the shorter tail. Empty and cons tails are disjoint, giving one result by finite-list induction.

**Dependencies/domain:** finite ordered tableAction list; well-formed tableActionList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2480, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2482.

```spectec
2480: def $unflatten_tableActionList'(tableActionList, eps)
2481:   = tableActionList
2482: def $unflatten_tableActionList'(
2483:     tableActionList, tableAction_h :: tableAction_t*)
2484:   = $unflatten_tableActionList'(
2485:       tableActionList tableAction_h, tableAction_t*)
```

<a id="unflatten-tableentrylist"></a>

## $unflatten_tableEntryList

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole wrapper seeds the tableEntryList accumulator with _EMPTY and the given finite ordered tableEntry list. Its empty/cons recursion appends each element by adjacency once, fixing the result.

**Dependencies/domain:** finite ordered tableEntry list; deterministic tableEntryList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2545.

```spectec
2545: def $unflatten_tableEntryList(tableEntry*)
2546:   = $unflatten_tableEntryList'(_EMPTY, tableEntry*)
```

<a id="unflatten-tableentrylist-prime"></a>

## $unflatten_tableEntryList_prime

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The tableEntryList accumulator returns unchanged on eps; on a cons with tableEntry head it appends that uniquely given head by adjacency and recurses on the shorter tail. Empty and cons tails are disjoint, giving one result by finite-list induction.

**Dependencies/domain:** finite ordered tableEntry list; well-formed tableEntryList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2547, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2549.

```spectec
2547: def $unflatten_tableEntryList'(tableEntryList, eps)
2548:   = tableEntryList
2549: def $unflatten_tableEntryList'(
2550:     tableEntryList, tableEntry_h :: tableEntry_t*)
2551:   = $unflatten_tableEntryList'(
2552:       tableEntryList tableEntry_h,
2553:       tableEntry_t*)
```

<a id="unflatten-tablekeylist"></a>

## $unflatten_tableKeyList

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole wrapper seeds the tableKeyList accumulator with _EMPTY and the given finite ordered tableKey list. Its empty/cons recursion appends each element by adjacency once, fixing the result.

**Dependencies/domain:** finite ordered tableKey list; deterministic tableKeyList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2414.

```spectec
2414: def $unflatten_tableKeyList(tableKey*)
2415:   = $unflatten_tableKeyList'(_EMPTY, tableKey*)
```

<a id="unflatten-tablekeylist-prime"></a>

## $unflatten_tableKeyList_prime

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The tableKeyList accumulator returns unchanged on eps; on a cons with tableKey head it appends that uniquely given head by adjacency and recurses on the shorter tail. Empty and cons tails are disjoint, giving one result by finite-list induction.

**Dependencies/domain:** finite ordered tableKey list; well-formed tableKeyList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2416, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2418.

```spectec
2416: def $unflatten_tableKeyList'(tableKeyList, eps)
2417:   = tableKeyList
2418: def $unflatten_tableKeyList'(
2419:     tableKeyList, tableKey_h :: tableKey_t*)
2420:   = $unflatten_tableKeyList'(
2421:       tableKeyList tableKey_h, tableKey_t*)
```

<a id="unflatten-tablepropertylist"></a>

## $unflatten_tablePropertyList

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole wrapper seeds the tablePropertyList accumulator with _EMPTY and the given finite ordered tableProperty list. Its empty/cons recursion appends each element by adjacency once, fixing the result.

**Dependencies/domain:** finite ordered tableProperty list; deterministic tablePropertyList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2654.

```spectec
2654: def $unflatten_tablePropertyList(tableProperty*)
2655:   = $unflatten_tablePropertyList'(_EMPTY, tableProperty*)
```

<a id="unflatten-tablepropertylist-prime"></a>

## $unflatten_tablePropertyList_prime

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The tablePropertyList accumulator returns unchanged on eps; on a cons with tableProperty head it appends that uniquely given head by adjacency and recurses on the shorter tail. Empty and cons tails are disjoint, giving one result by finite-list induction.

**Dependencies/domain:** finite ordered tableProperty list; well-formed tablePropertyList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2656, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:2658.

```spectec
2656: def $unflatten_tablePropertyList'(tablePropertyList, eps)
2657:   = tablePropertyList
2658: def $unflatten_tablePropertyList'(
2659:     tablePropertyList, tableProperty_h :: tableProperty_t*)
2660:   = $unflatten_tablePropertyList'(
2661:       tablePropertyList tableProperty_h,
2662:       tableProperty_t*)
```

<a id="unflatten-typeargumentlist"></a>

## $unflatten_typeArgumentList

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** An empty typeArgument sequence maps to _EMPTY; a cons sequence enters the typeArgumentList accumulator. The two input shapes are disjoint, and the accumulator appends each head by adjacency in fixed order.

**Dependencies/domain:** finite ordered typeArgument list; deterministic unflatten_typeArgumentList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1055, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1056.

```spectec
1055: def $unflatten_typeArgumentList(eps) = _EMPTY
1056: def $unflatten_typeArgumentList(typeArgument_h :: typeArgument_t*)
1057:   = $unflatten_typeArgumentList'(typeArgument_h, typeArgument_t*)
```

<a id="unflatten-typeargumentlist-prime"></a>

## $unflatten_typeArgumentList_prime

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The typeArgumentList accumulator returns unchanged on eps; on a cons with typeArgument head it appends that uniquely given head with a comma and recurses on the shorter tail. Empty and cons tails are disjoint, giving one result by finite-list induction.

**Dependencies/domain:** finite ordered typeArgument list; well-formed typeArgumentList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1058, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1059.

```spectec
1058: def $unflatten_typeArgumentList'(typeArgumentList, eps) = typeArgumentList
1059: def $unflatten_typeArgumentList'(typeArgumentList, typeArgument_h :: typeArgument_t*)
1060:   = $unflatten_typeArgumentList'(typeArgumentList ',' typeArgument_h, typeArgument_t*)
```

<a id="unflatten-typefieldlist"></a>

## $unflatten_typeFieldList

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole wrapper seeds the typeFieldList accumulator with _EMPTY and the given finite ordered typeField list. Its empty/cons recursion appends each element by adjacency once, fixing the result.

**Dependencies/domain:** finite ordered typeField list; deterministic typeFieldList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1815.

```spectec
1815: def $unflatten_typeFieldList(typeField*)
1816:   = $unflatten_typeFieldList'(_EMPTY, typeField*)
```

<a id="unflatten-typefieldlist-prime"></a>

## $unflatten_typeFieldList_prime

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The typeFieldList accumulator returns unchanged on eps; on a cons with typeField head it appends that uniquely given head by adjacency and recurses on the shorter tail. Empty and cons tails are disjoint, giving one result by finite-list induction.

**Dependencies/domain:** finite ordered typeField list; well-formed typeFieldList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1817, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:1818.

```spectec
1817: def $unflatten_typeFieldList'(typeFieldList, eps) = typeFieldList
1818: def $unflatten_typeFieldList'(typeFieldList, typeField_h :: typeField_t*)
1819:   = $unflatten_typeFieldList'(typeFieldList typeField_h, typeField_t*)
```

<a id="unflatten-typeparameterlist"></a>

## $unflatten_typeParameterList

**Tool result:** MAYBE. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The head/tail pattern (or premise) decomposes the typeParameter list, so only nonempty inputs succeed. That head seeds the typeParameterList accumulator, which appends each later element by adjacency in fixed order.

**Dependencies/domain:** nonempty finite ordered typeParameter list; deterministic typeParameterList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:334.

```spectec
334: def $unflatten_typeParameterList(typeParameter*)
335:   = $unflatten_typeParameterList'(typeParameter_h, typeParameter_t*)
336:   -- if typeParameter_h :: typeParameter_t* = typeParameter*
```

<a id="unflatten-typeparameterlistopt"></a>

## $unflatten_typeParameterListOpt

**Tool result:** MAYBE. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** An empty typeParameter sequence maps to _EMPTY; a nonempty sequence is enclosed in angle brackets after the deterministic typeParameterList fold. The constructors separate the cases.

**Dependencies/domain:** finite ordered typeParameter list; deterministic nonempty type-parameter fold.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:330, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:331.

```spectec
330: def $unflatten_typeParameterListOpt(eps) = _EMPTY
331: def $unflatten_typeParameterListOpt(typeParameter_h :: typeParameter_t*)
332:   = `< $unflatten_typeParameterList(typeParameter_h :: typeParameter_t*) `>
```

<a id="unflatten-typeparameterlist-prime"></a>

## $unflatten_typeParameterList_prime

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The typeParameterList accumulator returns unchanged on eps; on a cons with typeParameter head it appends that uniquely given head with a comma and recurses on the shorter tail. Empty and cons tails are disjoint, giving one result by finite-list induction.

**Dependencies/domain:** finite ordered typeParameter list; well-formed typeParameterList accumulator.

**Closed-call reduction review:** On a fixed closed finite list, an available empty or cons clause has a strict-tail helper: each step consumes one element and reaches one constructed normal form by induction. Where the source omits the empty case, the empty call has no root step and no competing reduct.

**Source:** spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:337, spectec/specs/p4/4-p4-ir/4.5-ir-to-surface.spectec:339.

```spectec
337: def $unflatten_typeParameterList'(typeParameterList, eps)
338:   = typeParameterList
339: def $unflatten_typeParameterList'(
340:     typeParameterList, typeParameter_h :: typeParameter_t*)
341:   = $unflatten_typeParameterList'(
342:       typeParameterList ',' typeParameter_h, typeParameter_t*)
```

<a id="update-archstate-e"></a>

## $update_archState_e

**Tool result:** YES. **Review verdict:** TRUE. **Classification:** no_counterexample.

**Definition and overlap check:** The sole equation replaces only ARCH.STATE with the supplied state; a record update has one output.

**Dependencies/domain:** well-formed arch record.

**Closed-call reduction review:** For a matching fixed closed record/list constructor, the right-hand side is a finite record update or explicit empty value and its empty helper has one normal form. If a required nonempty frame is absent, no root step exists. In either case there is no competing closed-call reduct.

**Source:** spectec/specs/p4/8-dynamic/8.01.2-eval-arch.spectec:64.

```spectec
64: def $update_archState_e(ARCH, archState) = ARCH[ .STATE = archState ]
```

<a id="update-objectstate-e"></a>

## $update_objectState_e

**Tool result:** MAYBE. **Review verdict:** UNKNOWN. **Classification:** unresolved.

**Definition and overlap check:** The first clause succeeds only for a found EXTERN object, rebuilding it with the supplied state and inserting it at the same ID. The `otherwise` eps clause fires only when that path cannot derive.

**Dependencies/domain:** finite functional store; deterministic find/add map; ordered otherwise semantics.

**Closed-call reduction review:** The earlier proof uses the interpreter’s functional-map contract. The declared raw source type is a set of key/value pairs (`spectec/specs/p4/0-aux/0.0-stdlib.spectec:253`), and a unique-key invariant or a closed-call joinability proof for every raw typed map was not established; this requested confluence verdict is therefore unresolved.

**Source:** spectec/specs/p4/8-dynamic/8.01.2-eval-arch.spectec:84, spectec/specs/p4/8-dynamic/8.01.2-eval-arch.spectec:91, spectec/targets/p4/builtins/maps.ml:45, spectec/targets/p4/builtins/maps.ml:68.

```spectec
84: def $update_objectState_e(ARCH_0, objectId, objectState) = ARCH_1
85:   -- if externObject = $find_object_e(ARCH_0, objectId)
86:   -- if EXTERN typeId `< theta `> `{ _ frame externMethodDefEnv `}
87:       = externObject
88:   -- if externObject_update
89:       = EXTERN typeId `< theta `> `{ objectState frame externMethodDefEnv `}
90:   -- if ARCH_1 = $add_object_e(ARCH_0, objectId, externObject_update)
91: def $update_objectState_e(ARCH, objectId, objectState) = eps
92:   -- otherwise
```

<a id="update-object-unqualified-e"></a>

## $update_object_unqualified_e

**Tool result:** MAYBE. **Review verdict:** UNKNOWN. **Classification:** unresolved.

**Definition and overlap check:** The rule filters store keys by suffix, but the proof needs a unique selected objectId and a settled interpretation of the filtered list matching the single objectId_found. Neither the source declaration nor this rule states that uniqueness invariant for arbitrary stores; no two feasible outputs were established.

**Dependencies/domain:** unique suffix match or precise filter-to-objectId contract; finite functional store; deterministic $filter_ and $add_object_e.

**Closed-call reduction review:** The unresolved source dependency prevents a closed-call joining proof.

**Source:** spectec/specs/p4/8-dynamic/8.01.2-eval-arch.spectec:74, spectec/specs/p4/0-aux/0.0-stdlib.spectec:197, spectec/targets/p4/builtins/maps.ml:68.

```spectec
74: def $update_object_unqualified_e(ARCH_0, id, object) = ARCH_1
75:   -- if `{ (objectId ':' _)* `} = ARCH_0.STORE
76:   -- if (objectId_id?
77:       = $ite<objectId?>($objectId_ends_with(objectId, id), objectId, eps))*
78:   -- if objectId_found
79:       = $filter_<objectId?>(objectId_id?*, (objectId_id? =/= eps)*)
80:   -- if ARCH_1 = $add_object_e(ARCH_0, objectId_found, object)
```

<a id="update-var-e"></a>

## $update_var_e

**Tool result:** MAYBE. **Review verdict:** UNKNOWN. **Classification:** unresolved.

**Definition and overlap check:** Qualified names update GLOBAL. Bare GLOBAL updates only on membership; BLOCK either updates its frame or falls back to GLOBAL when absent. LOCAL either updates the first frame containing the ID or pops a missing frame and recurses. Membership and nonmembership guards exclude each competing branch, and recursion shortens the finite frame stack.

**Dependencies/domain:** finite functional frames; decidable membership; deterministic $update_map; finite LOCAL.FRAMES.

**Closed-call reduction review:** The earlier proof uses the interpreter’s functional-map contract. The declared raw source type is a set of key/value pairs (`spectec/specs/p4/0-aux/0.0-stdlib.spectec:253`), and a unique-key invariant or a closed-call joinability proof for every raw typed map was not established; this requested confluence verdict is therefore unresolved.

**Source:** spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:115, spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:117, spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:121, spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:125, spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:129, spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:132, spectec/specs/p4/8-dynamic/8.01.1-eval-context.spectec:137, spectec/targets/p4/builtins/maps.ml:91.

```spectec
115: def $update_var_e(p, EC, '.' id, value) = EC[ .GLOBAL.FRAME = frame ]
116:   -- if frame = $update_map<id, value>(EC.GLOBAL.FRAME, id, value)
117: def $update_var_e(GLOBAL, EC, _BARE id, value) = EC[ .GLOBAL.FRAME = frame' ]
118:   -- if frame = EC.GLOBAL.FRAME
119:   -- if $in_set<id>(id, $dom_map<id, value>(frame))
120:   -- if frame' = $update_map<id, value>(frame, id, value)
121: def $update_var_e(BLOCK, EC, _BARE id, value) = EC[ .BLOCK.FRAME = frame' ]
122:   -- if frame = EC.BLOCK.FRAME
123:   -- if $in_set<id>(id, $dom_map<id, value>(frame))
124:   -- if frame' = $update_map<id, value>(frame, id, value)
125: def $update_var_e(BLOCK, EC, _BARE id, value)
126:   = $update_var_e(GLOBAL, EC, _BARE id, value)
127:   -- if frame = EC.BLOCK.FRAME
128:   -- if ~$in_set<id>(id, $dom_map<id, value>(frame))
129: def $update_var_e(LOCAL, EC, _BARE id, value)
130:   = $update_var_e(BLOCK, EC, _BARE id, value)
131:   -- if eps = EC.LOCAL.FRAMES
132: def $update_var_e(LOCAL, EC, _BARE id, value)
133:   = EC[ .LOCAL.FRAMES = frame_h' :: frame_t* ]
134:   -- if frame_h :: frame_t* = EC.LOCAL.FRAMES
135:   -- if $in_set<id>(id, $dom_map<id, value>(frame_h))
136:   -- if frame_h' = $update_map<id, value>(frame_h, id, value)
137: def $update_var_e(LOCAL, EC, _BARE id, value)
138:   = EC_pop'[ .LOCAL.FRAMES = frame_h :: EC_pop'.LOCAL.FRAMES ]
139:   -- if frame_h :: frame_t* = EC.LOCAL.FRAMES
140:   -- if ~$in_set<id>(id, $dom_map<id, value>(frame_h))
141:   -- if EC_pop = EC[ .LOCAL.FRAMES = frame_t* ]
142:   -- if EC_pop' = $update_var_e(LOCAL, EC_pop, _BARE id, value)
```
