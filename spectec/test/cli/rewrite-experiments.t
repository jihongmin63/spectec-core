Independent experiment modes export exactly one problem without calling tools.

  $ SPEC=../rewrite/encoding.spectec
  $ spectec confluence --emit --crc-strategy base --symbol '$same' $SPEC > base.mod 2> base.err
  $ test -s base.mod
  $ grep -E '^rules=[0-9]+ conditions=[0-9]+$' base.err > /dev/null
  $ spectec confluence --emit --crc-strategy inline --symbol '$same' $SPEC > inline.mod 2>/dev/null
  $ test -s inline.mod

Pairwise equality changes the actual checked module, and explicit adaptive
keeps the default output.

  $ spectec confluence --emit --crc-strategy base --equality-encoding adaptive --symbol '$same' $SPEC > adaptive.mod 2>/dev/null
  $ cmp base.mod adaptive.mod
  $ spectec confluence --emit --crc-strategy base --equality-encoding pairwise --symbol '$same' $SPEC > pairs.mod 2>/dev/null
  $ cmp -s base.mod pairs.mod; test $? -eq 1

Wrapped carry requires an isolated plain-TRS experiment, even when emitting.

  $ IMP=../../specs/impty/base/spec.spectec
  $ spectec termination --emit --symbol '$lookup_id_type' --unravel-carry wrapped --no-child-split --no-integer-retry $IMP > wrapped.trs 2>/dev/null
  $ grep unravel_keep wrapped.trs > /dev/null
  $ spectec termination --emit --symbol '$lookup_id_type' --unravel-carry wrapped $IMP
  --unravel-carry wrapped requires --no-child-split --no-integer-retry and the plain TRS without --child-report
  [2]

Fixed CRC strategies cannot accidentally enable the adaptive retry ladder.

  $ spectec confluence --symbol '$same' --crc-strategy inline --crc-normalize $SPEC
  --crc-strategy and --crc-normalize are mutually exclusive
  [2]
  $ spectec confluence --all --emit $SPEC
  --emit takes exactly one --symbol
  [2]
  $ spectec confluence --symbol '$same' --emit $SPEC
  --emit requires an explicit --crc-strategy
  [2]

Unknown experiment settings fail before elaboration or solver execution.

  $ spectec rewrite --equality-encoding unknown $SPEC
  --equality-encoding must be adaptive or pairwise
  [2]
  $ spectec confluence --symbol '$same' --crc-strategy unknown $SPEC
  --crc-strategy must be base, inline, unravel, unravel-bare, or rebind
  [2]
