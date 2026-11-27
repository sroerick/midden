(* Public interface for Midden.Values
   (spec.midden.borg.log#log/values). The store representation is private:
   callers observe values through add, get and mem only. *)

type kind = Doc | Schema | Lens | Program

type t

val empty : t

val add : t -> kind -> bytes -> string * t

val get : t -> string -> (kind * bytes) option

val mem : t -> string -> bool

val kind_of_string : string -> kind option

val string_of_kind : kind -> string
