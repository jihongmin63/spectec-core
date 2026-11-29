TRS mode uses its own ground syntax and never invokes Maude.

  $ cat > tiny.spectec <<'SPEC'
  > dec $id(nat) : nat
  > def $id(nat) = nat
  > dec $grow(nat) : nat
  > def $grow(nat) = $grow($(nat + 1))
  > SPEC
  $ export SPECTEC_MAUDE_BIN=/bin/false
  $ spectec run --trs --start '$id(bone)' tiny.spectec | sed '/^trs-summary/d'
  search: COMPLETE
  normal-form: bone
  $ spectec run --trs --start '$grow(bzero)' --max-states 4 tiny.spectec > limited
  [3]
  $ head -1 limited
  search: STATE_LIMIT
  $ spectec run --trs --structural --start 'bone' tiny.spectec
  --trs and --structural are mutually exclusive
  [2]
  $ spectec run --trs --max-states 0 --start 'bone' tiny.spectec
  --max-states must be positive
  [2]
  $ spectec run --trs --start '$id(bone)' --trace-dir traces tiny.spectec >/dev/null
  $ spectec run --trs --replay-trace traces/0000/normal-0000.trace tiny.spectec
  trace: REPLAYED (1 steps)

Malformed input cannot hide a successful neighbor, and still fails the batch.

  $ printf '@\n' > bad.p4
  $ spectec run --trs --p4 bad.p4 --start '$id(bone)' tiny.spectec > batch 2>/dev/null
  [1]
  $ sed -n '/^===/p; /^search:/p; /^normal-form:/p' batch
  === bad.p4 ===
  === --start ===
  search: COMPLETE
  normal-form: bone
