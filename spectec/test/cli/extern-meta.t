  $ cat > valid.watsup <<'SPEC'
  > extern syntax json
  > 
  > syntax val =
  >   | V
  >   | EXT json
  > 
  > extern relation External:
  >   |- val : val
  >   hint(input %0)
  > 
  > relation Eval:
  >   |- val : val
  >   hint(input %0)
  > 
  > rulegroup Eval/main {
  >   rule Eval/v:
  >     |- V : V
  >   rule Eval/ext:
  >     |- EXT json : val
  >     -- External:
  >       |- EXT json : val
  > }
  > SPEC

The three meta2 compatibility forms elaborate together.

  $ spectec elab valid.watsup > /dev/null

An external relation is available in conditions and in the Maude signature,
but has neither a slice root nor defining equations.

  $ spectec rewrite --ctrs --list-symbols valid.watsup 2>/dev/null | grep -c '^Eval$'
  1
  $ spectec rewrite --ctrs --list-symbols valid.watsup 2>/dev/null | grep -c '^External$' || true
  0
  $ spectec rewrite --ctrs --symbol Eval valid.watsup 2>/dev/null > valid.maude
  $ grep -c '^  op External ' valid.maude
  1
  $ grep -Ec '^  c?eq External' valid.maude || true
  0

A rulegroup cannot contain a rule for a different relation.

  $ sed 's/rule Eval\/v:/rule Other\/v:/' valid.watsup > mismatched-group.watsup
  $ spectec elab mismatched-group.watsup > mismatch.out 2>&1; test $? = 1
  $ grep -F 'rule relation Other does not match group relation Eval' mismatch.out
  error: rule relation Other does not match group relation Eval

An external relation cannot acquire local rules.

  $ cat > rule-for-extern.watsup <<'SPEC'
  > syntax val = V
  > 
  > extern relation External:
  >   |- val : val
  >   hint(input %0)
  > 
  > rule External/bad:
  >   |- V : V
  > SPEC
  $ spectec elab rule-for-extern.watsup > extern-rule.out 2>&1; test $? = 1
  $ grep -F 'cannot add rule to external relation External' extern-rule.out
  error: cannot add rule to external relation External

An otherwise rule must be the group's only rule.

  $ cat > mixed-otherwise.watsup <<'SPEC'
  > syntax val = V
  > 
  > relation Eval:
  >   |- val : val
  >   hint(input %0)
  > 
  > rulegroup Eval/bad {
  >   rule Eval/fallback:
  >     |- V : V
  >     -- otherwise
  >   rule Eval/ordinary:
  >     |- V : V
  > }
  > SPEC
  $ spectec elab mixed-otherwise.watsup > mixed.out 2>&1; test $? = 1
  $ grep -F 'cannot have other rules alongside an otherwise rule' mixed.out
  error: cannot have other rules alongside an otherwise rule

A group cannot contain multiple otherwise rules.

  $ cat > multiple-otherwise.watsup <<'SPEC'
  > syntax val = V
  > 
  > relation Eval:
  >   |- val : val
  >   hint(input %0)
  > 
  > rulegroup Eval/bad {
  >   rule Eval/first:
  >     |- V : V
  >     -- otherwise
  >   rule Eval/second:
  >     |- V : V
  >     -- otherwise
  > }
  > SPEC
  $ spectec elab multiple-otherwise.watsup > multiple.out 2>&1; test $? = 1
  $ grep -F 'cannot use multiple otherwise rules in a rule group' multiple.out
  error: cannot use multiple otherwise rules in a rule group
