(* Public interface for Midden_store.Store. The durable write path keeps
   commits and values as truth; heads and schema_refs are derived indexes. *)

type t

type error =
  | Conflict of string option
  | Unknown_schema of string
  | Invalid_document of Midden.Schema.error
  | Bad_entity of string
  | Bad_attribution of string
  | Schema_change of { entity : string; current : string; requested : string }
  | Schema_conflict of { name : string; registered : string; requested : string }
  | Unsupported_default_view of string
  | Corrupt of string
  | Postgres of string

val string_of_error : error -> string

val config_from_env : unit -> Db.config

val connect : ?size:int -> Db.config -> t

val connect_env : ?size:int -> unit -> t

val ping : t -> unit

type registered = { name : string; version : int; hash : string }

val register_schema : t -> Midden.Csexp.t -> (registered, error) result

type receipt = { seq : int; tx : string; at : string; head : string }

type stored = {
  seq : int;
  entity : string;
  author : string;
  actor : string option;
  reason : string option;
  schema : string;
  tx : string;
  at : string;
  document : Midden.Csexp.t;
}

val put :
  t ->
  entity:string ->
  prev:string option ->
  schema:string ->
  author:string ->
  ?actor:string ->
  ?reason:string ->
  Midden.Csexp.t ->
  (receipt, error) result

val get : t -> entity:string -> (stored option, error) result

val history :
  t -> entity:string -> (Midden.Log_commits.t list, error) result

type head = Midden.Log_refs.head = {
  entity : string;
  head : string option;
  schema : string option;
  seq : int;
}

val head : t -> entity:string -> (head option, error) result

val heads : t -> (head list, error) result

val rebuild_default_view : t -> schema:string -> (unit, error) result

val rebuild_heads : t -> (unit, error) result
