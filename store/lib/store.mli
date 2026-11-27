(* Public interface for Midden_store.Store. The durable write path keeps
   commits and values as truth; heads and schema_refs are derived indexes. *)

type t

type error =
  | Conflict of { entity : string; head : string option }
  | Unknown_schema of string
  | Unknown_schema_version of { name : string; version : int }
  | Invalid_document of Midden.Schema.error
  | Bad_entity of string
  | Bad_attribution of string
  | Bad_schema_name of string
  | Duplicate_write of string
  | Schema_change of { entity : string; current : string; requested : string }
  | Schema_conflict of { name : string; registered : string; requested : string }
  | Invalid_lens of Midden.Schema.error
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

(* One write in a group. [schema] is a registered schema hash and [prev]
   is the head the caller read. A group shares one tx UUID and one
   timestamp, and its commits take consecutive seq values in list order. *)
type write = {
  entity : string;
  prev : string option;
  schema : string;
  reason : string option;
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

(* [tx] validates every document and checks every [prev] before writing
   any row: all writes commit or none does. An empty list is [Ok []]. *)
val tx :
  t -> author:string -> ?actor:string -> write list -> (receipt list, error) result

val get : t -> entity:string -> (stored option, error) result

val get_as :
  t -> entity:string -> version:int -> (stored option, error) result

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
