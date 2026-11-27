(* Public interface for Midden.Declarative
   (spec.midden.borg.projections#projections/declarative). *)

type cmp = Eq | Ne | Lt | Le | Gt | Ge

type literal = Str of string | Int of int | Bool of bool | Null

type predicate =
  | Compare of string * cmp * literal
  | Not of predicate
  | And of predicate list
  | Or of predicate list

type column = Field of string | Renamed of { output : string; source : string }

type aggregate = Count | Sum of string

type t = {
  name : string;
  schema : string;
  version : int;
  group : string list;
  where : predicate option;
  columns : column list;
  index : string list list;
  aggregates : aggregate list;
}

type error = Malformed of string | Not_retractable of string

val of_csexp : Csexp.t -> (t, error) result

val to_csexp : t -> Csexp.t

val form_hash : t -> string

val string_of_error : error -> string
