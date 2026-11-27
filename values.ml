(* Midden.Values (spec.midden.borg.log#log/values): documents and schemas
   are immutable values addressed by the sha256 of their exact bytes.

   A value is raw bytes plus the kind it was first written under; its
   address is the lowercase hex sha256 of those bytes. The store is
   write-once: adding bytes whose address is already present returns the
   address and leaves the store untouched, so the kind of the first write
   wins and equality of two values is comparison of their addresses. No
   operation updates or deletes an existing entry (deletion belongs to
   log.deletion). M1 hoists this out of Postgres: the table is only the
   storage slice, so the relation lives here over bytes. *)

type kind = Doc | Schema | Lens | Program

let string_of_kind = function
  | Doc -> "doc"
  | Schema -> "schema"
  | Lens -> "lens"
  | Program -> "program"

(* Exactly the four spellings; anything else is not a kind. *)
let kind_of_string = function
  | "doc" -> Some Doc
  | "schema" -> Some Schema
  | "lens" -> Some Lens
  | "program" -> Some Program
  | _ -> None

module Table = Map.Make (String)

type t = (kind * bytes) Table.t

let empty = Table.empty

let hash bytes =
  Digestif.SHA256.(to_hex (digest_string (Bytes.to_string bytes)))

let add store kind bytes =
  let bytes = Bytes.copy bytes in
  let address = hash bytes in
  if Table.mem address store then (address, store)
  else (address, Table.add address (kind, bytes) store)

let get store address =
  match Table.find_opt address store with
  | None -> None
  | Some (kind, bytes) -> Some (kind, Bytes.copy bytes)

let mem store address = Table.mem address store
