The rewrite CLI keeps a size-ranked symbol list and rejects removed entry
points and options.

  $ SPEC=../../specs/impty/base/spec.spectec
  $ spectec rewrite --list-symbols $SPEC 2>/dev/null | head -2
  $lookup_id_type	19
  $lookup_id_value	19

  $ spectec scc --help >/dev/null 2>&1
  [1]
  $ spectec rewrite --sizes $SPEC >/dev/null 2>&1
  [1]
  $ spectec run --emit $SPEC >/dev/null 2>&1
  [1]
  $ spectec termination --itrs --symbol '$no-such-symbol' $SPEC >/dev/null 2>&1
  [1]

The structural executor and the TRS explorer are gone; their flags are
rejected by the command parser.

  $ spectec run --structural --start 'true' $SPEC >/dev/null 2>&1
  [1]
  $ spectec run --trs --start 'true' $SPEC >/dev/null 2>&1
  [1]
  $ spectec run --max-states 1 --start 'true' $SPEC >/dev/null 2>&1
  [1]
  $ spectec run --trace-dir d --start 'true' $SPEC >/dev/null 2>&1
  [1]
  $ spectec run --replay-trace f $SPEC >/dev/null 2>&1
  [1]
