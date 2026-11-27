(* Public interface for Midden.Log_refs
   (spec.midden.borg.log#log/refs). The head map is private; find, fold and
   rebuild are the only observations. *)

type head = {
  entity : string;
  head : string option;
  schema : string option;
  seq : int;
}

type t

type error = Stale_seq of { entity : string; have : int; got : int }

val empty : t

val advance : t -> head -> (t, error) result

val find : t -> string -> head option

val fold : t -> head list

val rebuild : head list -> (t, error) result

val string_of_error : error -> string
