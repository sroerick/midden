(* Public interface for Midden.Projection
   (spec.midden.borg.projections#projections/contract). The row table is
   private; empty, apply, get and fold are the intended surface. *)

type meta = {
  seq : int;
  entity : string;
  author : string;
  actor : string option;
  reason : string option;
  tx : string;
  at : string;
}

type step = {
  before : Csexp.t option;
  after : Csexp.t option;
  meta : meta;
}

type value =
  | Text of string
  | Int of int
  | Bool of bool
  | Null
  | Array of value list
  | Json of string

type row = (string * value) list

type op =
  | Upsert of string * row
  | Delete of string
  | Add of { key : string; column : string; delta : int }
  | Subtract of { key : string; column : string; delta : int }

type t

type error =
  | Missing_row of string
  | Type_mismatch of { key : string; column : string }

val empty : t

val apply : t -> op list -> (t, error) result

val get : t -> string -> row option

val fold : t -> (string * row) list

val string_of_error : error -> string
