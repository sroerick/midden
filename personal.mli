(* Public interface for Midden.Personal
   (spec.midden.borg.projections#projections/personal-data). *)

type error = Personal_field of string

val is_personal : Schema.schema -> string -> bool

val projectable : Schema.schema -> string -> (unit, error) result

val handle : entity:string -> field:string -> string

val string_of_error : error -> string
