(* Public interface for Midden.Schema
   (spec.midden.borg.schema#schema/declaration/form and
   spec.midden.borg.schema#schema/lenses). *)

type atom_type = String | Int | Bool | Time | Bytes | Any

type field_type = Atom of atom_type | Ref of string | List of atom_type

type modifier = Optional | Personal

type field = { name : string; typ : field_type; modifiers : modifier list }

type step =
  | Rename of string * string
  | Add of string * atom_type * string
  | Drop of string

type schema = {
  name : string;
  version : int;
  fields : field list;
  lens : (int * step list) option;
}

type error =
  | Malformed of string
  | Bad_version of string
  | Duplicate_field of string
  | Bad_type of string
  | Bad_modifier of string
  | Empty_fields
  | Unsupported_step of string
  | Lens_source of string
  | Step_failed of string
  | Bad_document of string

val of_csexp : Csexp.t -> (schema, error) result

val to_csexp : schema -> Csexp.t

val string_of_error : error -> string

val validate_document : schema -> Csexp.t -> (Csexp.t, error) result

val lens_of_schema : schema -> (int * step list) option

val lens_total : schema -> schema -> (unit, error) result

val apply_lens :
  schema -> schema -> Csexp.t -> (Csexp.t, error) result
