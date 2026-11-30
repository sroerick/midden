(* Public interface for Midden_store.Store. The durable write path keeps
   commits and values as truth; heads, schema_refs, default views, and
   declarative projections are derived indexes. *)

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
  | Bad_projection of string
  | Unknown_projection of string
  | Bad_subscription of string
  | Unknown_cursor of string
  | Stale_ack of { name : string; have : int; got : int }
  | Corrupt of string
  | Postgres of string

val string_of_error : error -> string

val config_from_env : unit -> Db.config

val connect : ?size:int -> Db.config -> t

val connect_env : ?size:int -> unit -> t

val pool : t -> Db.pool

val ping : t -> unit

(* Lock-free, kind-blind content-addressed blob surface over midden_values. *)
val put_blob : t -> string -> (string, error) result
val get_blob : t -> string -> (string option, error) result
val blob_len : t -> string -> (int option, error) result
val has_blob : t -> string -> (bool, error) result

type registered = { name : string; version : int; hash : string }

val register_schema : t -> Midden.Csexp.t -> (registered, error) result

type receipt = { seq : int; tx : string; at : string; head : string }

type delete_receipt = { seq : int; tx : string; at : string }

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

(* Append a tombstone commit (head = None, schema = None), removing the
   entity from its default view and retracting it from declarative
   projections while preserving full commit history. *)
val delete :
  t ->
  entity:string ->
  prev:string option ->
  author:string ->
  ?actor:string ->
  ?reason:string ->
  unit ->
  (delete_receipt, error) result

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

(* [midden_schema_refs] is the derived name-to-latest-schema index; it can
   be recomputed from the stored versions alone. *)
val rebuild_schema_refs : t -> (unit, error) result

(* Durable declarative projections (Midden.Declarative). *)
type projection_info = {
  name : string;
  form_hash : string;
  schema_name : string;
  schema_version : int;
  cursor_seq : int;
}

val define_projection : t -> Midden.Csexp.t -> (projection_info, error) result

val rebuild_projection : t -> name:string -> (unit, error) result

val list_projections : t -> (projection_info list, error) result

(* Durable subscription cursors (Midden.Subscriptions). *)
type subscription_event = {
  commit : Midden.Log_commits.t;
  schema_name : string option;
  document : Midden.Csexp.t option;
}

val subscribe :
  t ->
  name:string ->
  after:int ->
  schemas:string list ->
  (Midden.Subscriptions.cursor, error) result

val poll :
  t ->
  name:string ->
  ?limit:int ->
  unit ->
  (subscription_event list, error) result

val ack :
  t ->
  name:string ->
  seq:int ->
  (Midden.Subscriptions.cursor, error) result

val cursor_status :
  t ->
  name:string ->
  (Midden.Subscriptions.cursor option, error) result

(* Peer sync and namespace isolation ('local' | 'ns/<peer>'). *)
type commit_window_row = {
  commit : Midden.Log_commits.t;
  prev_chain : string option;
  schema_bytes : string option;
  doc_bytes : string option;
}

val commits_window :
  t ->
  ?namespace:string ->
  ?schemas:string list ->
  after_seq:int ->
  limit:int ->
  unit ->
  (commit_window_row list, error) result

val apply_peer_window :
  t ->
  peer:string ->
  ?blobs:(string * string) list ->
  commit_window_row list ->
  (int, error) result

val head_in : t -> namespace:string -> entity:string -> (head option, error) result

val heads_in : t -> namespace:string -> (head list, error) result

val get_in : t -> namespace:string -> entity:string -> (stored option, error) result
