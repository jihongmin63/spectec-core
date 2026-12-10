(** Plain ARI TRS export of the same typed unraveling used by TPDB. *)
val of_unraveled : Unravel.unraveled -> (string * Unravel.stats, string) result

val of_system : Rewrite_system.t -> (string * Unravel.stats, string) result
