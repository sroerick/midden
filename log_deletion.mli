(* Public interface for Midden.Log_deletion
   (spec.midden.borg.log#log/deletion): tombstones and crypto-shredding of
   :personal fields. The commit list, the shared values and the key ring are
   private; [commits], [values], [open_], [key_ids] and [excisions] are the
   observations. *)

type error =
  | Malformed of string
  | Unknown_author of string
  | Key_destroyed of string
  | Unknown_key of { author : string; key_id : string }
  | Unreadable of { author : string; key_id : string }
  | Bad_envelope of string
  | Stale_seq of { entity : string; have : int; got : int }
  | No_such_field of { entity : string; field : string }

type t

val empty : t

val string_of_error : error -> string

(* Ordinary delete: append a commit whose head is None. The caller names the
   entity's current head in [spec.prev]; [spec.seq] must be > 0 and exceed
   the global log's last assigned seq. *)
type spec = {
  seq : int;
  entity : string;
  prev : string option;
  schema : string option;
  author : string;
  actor : string option;
  reason : string option;
  tx : string;
  at : string;
}

val tombstone : t -> spec -> (t, error) result

val commits : t -> Log_commits.t list

(* Shared values, addressed by sha256 of their exact bytes. A delete or an
   excision never removes a row, so a value another entity also points at
   stays readable. *)
val put_value : t -> string -> string * t

val get_value : t -> string -> string option

val values : t -> string list

(* The per-author key ring, held outside the values table. *)
val mint : ?secret:string -> t -> string -> (t, error) result

val rotate : ?secret:string -> t -> string -> (t, error) result

val destroy : t -> string -> (t, error) result

val authors : t -> string list

val key_ids : t -> string -> string list

val is_destroyed : t -> string -> bool

(* Sealing a :personal field: authenticated, key-bound envelope under the
   author's active key version, stored as a shared value. [open_envelope]
   verifies and decrypts raw envelope bytes for [(entity, field)], refusing
   malformed or tampered/relocated envelopes with [Bad_envelope], unknown key
   versions with [Unknown_key], and destroyed author keys with [Unreadable].
   [open_] looks up the stored envelope for [(entity, field)] and delegates
   to [open_envelope]. *)
val seal :
  t -> author:string -> entity:string -> field:string -> string -> (string * t, error) result

val open_envelope :
  t -> entity:string -> field:string -> envelope:string -> (string, error) result

val open_ : t -> entity:string -> field:string -> (string, error) result

(* Excision: destroy the author's key and record the event as a tombstone in
   the log. Commit rows and shared non-personal values stay intact. *)
val excise : t -> spec -> (t, error) result

val excisions : t -> (string * string) list
