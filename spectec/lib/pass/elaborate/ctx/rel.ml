open Lang

type t = Extern of Il.reltyp | Defined of Il.reltyp * Il.rule list

let signature = function Extern reltyp | Defined (reltyp, _) -> reltyp

let to_string = function
  | Extern reltyp -> "extern " ^ Il.Print.string_of_reltyp reltyp
  | Defined (reltyp, rules) ->
      Il.Print.string_of_reltyp reltyp
      ^ " =\n"
      ^ String.concat "\n   " (List.map Il.Print.string_of_rule rules)
