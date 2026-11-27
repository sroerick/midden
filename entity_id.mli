(** Deterministic UUIDv5-shaped entity identifiers for natural-keyed entities.

    Derived from [SHA-256(namespace || 0x00 || key)] with RFC 4122 version 5
    and variant bits set, formatted as canonical lowercase [8-4-4-4-12] hex.
    Two instances given the same [(namespace, key)] derive the exact same
    PostgreSQL-valid entity UUID. *)

val of_key : namespace:string -> string -> string
(** [of_key ~namespace key] returns a canonical lowercase UUID string. *)
