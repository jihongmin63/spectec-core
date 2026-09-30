module Rewrite_system = Rewrite_system
module Crc_surface = Crc_surface
module To_ctrs = To_ctrs
module Defunctionalize = Defunctionalize
module Monomorphize = Monomorphize
module Gensym = Gensym
module Builtin = Builtin

type target = Pipeline.target = Analysis | Termination_analysis | Execution

type compilation = Pipeline.compilation = {
  spec : Lang.Il.spec;
  system : Rewrite_system.t;
}

let compile = Pipeline.compile
let def_symbols = Pipeline.def_symbols
