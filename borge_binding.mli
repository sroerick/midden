(* Public interface for Midden.Borge_binding
   (spec.midden.borg.schema#schema/borge-binding). *)

type pin = {
  name : string;
  hash : string;
  well_formed : string option;
  lens_total : string option;
}

type error =
  | Malformed of string
  | Bad_hash of string
  | Drift of { name : string; pinned : string; registered : string }

val of_csexp : Csexp.t -> (pin list, error) result

val schema_hash : Schema.schema -> string

val check :
  pin list -> (string * Schema.schema) list -> (unit, error) result

val string_of_error : error -> string
