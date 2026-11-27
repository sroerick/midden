(** Pure flat-file Midden backend for offline CLI tools (no Postgres).

    Layout under [root]:
      values/<sha256>   immutable content-addressed bytes (csexp docs, schemas,
                        Base-243 trees, or raw byte blobs)
      commits.csexp     length-delimited canonical commit records, fsynced
      lock              flock/lockf advisory lock *)

type t

type stored = {
  commit : Midden.Log_commits.t;
  document : Midden.Csexp.t;
}

val open_dir : string -> t
val root : t -> string

val put_blob : t -> string -> string
val get_blob : t -> string -> string option
val has_blob : t -> string -> bool

val register_schema : t -> Midden.Csexp.t -> (string, string) result
val schema_by_hash : t -> string -> Midden.Schema.schema option

val put :
  t ->
  entity:string ->
  prev:string option ->
  schema:string ->
  author:string ->
  ?actor:string ->
  ?reason:string ->
  Midden.Csexp.t ->
  (Midden.Log_commits.t, string) result

val delete :
  t ->
  entity:string ->
  prev:string option ->
  author:string ->
  ?actor:string ->
  ?reason:string ->
  unit ->
  (Midden.Log_commits.t, string) result

val get : t -> entity:string -> stored option
val head : t -> entity:string -> Midden.Log_refs.head option
val heads : t -> Midden.Log_refs.head list
val commits : t -> Midden.Log_commits.t list
val commits_with_prev : t -> (Midden.Log_commits.t * string option) list
