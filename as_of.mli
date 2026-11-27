(* Public interface for Midden.As_of
   (spec.midden.borg.projections#projections/as-of). *)

val latest : (int * 'a) list -> at_most:int -> 'a option

val replay_through : (int * 'a) list -> at_most:int -> (int * 'a) list
