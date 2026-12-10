let resolve_bin explicit =
  Trs_tool.resolve ?explicit ~env:"SPECTEC_TTT2_BIN"
    ~candidates:[ "spectec/tools/ttt2/ttt2-wrapper"; "tools/ttt2/ttt2-wrapper" ]
    ()

let check ?ttt2_bin ~budget ~input () =
  let bin = resolve_bin ttt2_bin in
  Trs_tool.check ~slack:5 ~bin ~ext:".trs"
    ~argv:(fun bin file budget -> [ bin; file; string_of_int budget ])
    ~budget ~input ()
