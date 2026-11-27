(* Public interface for Midden.Rebuild
   (spec.midden.borg.projections#projections/rebuild-and-swap). Live,
   building and previous tables are private; the decision functions are the
   only way to change them. *)

type 'a t

type error = Busy of string | No_build of string

val empty : 'a t

val live : 'a t -> string -> 'a option

val previous : 'a t -> string -> 'a option

val begin_build : 'a t -> string -> 'a -> ('a t, error) result

val swap : 'a t -> string -> ('a t, error) result

val drop_previous : 'a t -> string -> 'a t

val string_of_error : error -> string
