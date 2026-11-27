(* Public interface for Midden.Subscriptions
   (spec.midden.borg.projections#projections/subscriptions). The cursor map
   is private; a cursor can only move forward through ack. *)

type cursor = { name : string; after : int; schemas : string list }

type t

type error =
  | Duplicate_cursor of string
  | Unknown_cursor of string
  | Stale_ack of { name : string; have : int; got : int }

val empty : t

val subscribe :
  t -> name:string -> after:int -> schemas:string list -> (t, error) result

val pending :
  t -> name:string -> (int * string * 'a) list -> (int * string * 'a) list

val ack : t -> name:string -> seq:int -> (t, error) result

val cursor_of : t -> string -> cursor option
