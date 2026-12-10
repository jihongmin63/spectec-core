let resolve_bin explicit =
  Trs_tool.resolve ?explicit ~env:"SPECTEC_NATTPP_BIN"
    ~candidates:[ "spectec/tools/nattpp/natt++"; "tools/nattpp/natt++" ]
    ()

let check ?nattpp_bin ~budget ~input () =
  let bin = resolve_bin nattpp_bin in
  Trs_tool.check ~bin ~ext:".ari"
    ~argv:(fun bin file _budget -> [ bin; file ])
    ~budget ~input ()
