The rewrite group emits and runs the executable Maude module; the size-ranked
symbol list moved to verify slice. Removed entry points and options are
rejected.

  $ SPEC=../../specs/impty/base/spec.spectec
  $ spectec rewrite emit $SPEC 2>/dev/null | grep -c '^mod SPEC is$'
  1
  $ spectec verify slice --list-symbols $SPEC 2>/dev/null | head -2
  $lookup_id_type	19
  $lookup_id_value	19

  $ spectec scc --help >/dev/null 2>&1
  [1]
  $ spectec rewrite $SPEC >/dev/null 2>&1
  [1]
  $ spectec rewrite emit --ctrs $SPEC >/dev/null 2>&1
  [1]
  $ spectec rewrite emit --list-symbols $SPEC >/dev/null 2>&1
  [1]
  $ spectec rewrite emit --sizes $SPEC >/dev/null 2>&1
  [1]
  $ spectec rewrite run --emit $SPEC >/dev/null 2>&1
  [1]
  $ spectec verify termination --itrs --symbol '$no-such-symbol' $SPEC >/dev/null 2>&1
  [1]

The structural executor and the TRS explorer are gone; their flags are
rejected by the command parser.

  $ spectec rewrite run --structural --start 'true' $SPEC >/dev/null 2>&1
  [1]
  $ spectec rewrite run --trs --start 'true' $SPEC >/dev/null 2>&1
  [1]
  $ spectec rewrite run --max-states 1 --start 'true' $SPEC >/dev/null 2>&1
  [1]
  $ spectec rewrite run --trace-dir d --start 'true' $SPEC >/dev/null 2>&1
  [1]
  $ spectec rewrite run --replay-trace f $SPEC >/dev/null 2>&1
  [1]
