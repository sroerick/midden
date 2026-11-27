(* Public interface for Midden.Health
   (spec.midden.borg.projections#projections/failure). *)

type t =
  | Healthy of int
  | Unhealthy of { seq : int; entity : string; error : string }

val healthy : int -> t

val fail : t -> seq:int -> entity:string -> error:string -> t

val last_good : t -> int

val is_healthy : t -> bool

val string_of : t -> string
