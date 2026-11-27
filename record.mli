(* Public interface for Midden.Record
   (spec.midden.borg.schema#schema/encoding/canonical-record). *)

type field = string * Csexp.t

type error = Duplicate_key of string

val canonical : field list -> (Csexp.t, error) result

val integer : int -> Csexp.t

val string_of_error : error -> string
