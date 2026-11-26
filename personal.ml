(* Midden.Personal
   (spec.midden.borg.projections#projections/personal-data): the
   projection-side policy for :personal fields.

   Excision (log.deletion) destroys a key so a personal value becomes
   unreadable, but a projection that copied the plaintext would survive
   the excision. So a projection never reads a personal field: the
   definition-time check refuses one, and a program itself only ever
   sees the opaque handle [handle] returns, derived from the entity and
   the field name rather than from the value.

   The module does not read a value, encrypt or decrypt, mint or rotate
   a key, or read the log; key storage and rotation belong to
   log.deletion's design, not to this leaf. *)

type error = Personal_field of string

let string_of_error = function
  | Personal_field name ->
      Printf.sprintf "field %S is personal and cannot be projected" name

(* [is_personal schema name] answers whether the schema's field [name]
   carries :personal. An unknown field name is not personal: whether a
   field exists at that version is the schema reader's check, not this
   one. *)
let is_personal (schema : Schema.schema) name =
  match
    List.find_opt
      (fun (field : Schema.field) -> String.equal field.Schema.name name)
      schema.Schema.fields
  with
  | Some field -> List.mem Schema.Personal field.Schema.modifiers
  | None -> false

(* [projectable schema name] is the definition-time refusal, called on
   every field name a projection actually reads. Index names output
   columns, and a column whose source is personal has already been
   refused, so an index needs no separate check. *)
let projectable schema name =
  if is_personal schema name then Error (Personal_field name) else Ok ()

(* The opaque token a program sees in place of a personal value: sha256
   of the entity, one 0x00 byte, and the field name, lowercase hex. It
   is stable per (entity, field), so a program can group or join on
   identity, and it is derived from the names rather than the plaintext,
   so it says nothing about the value. *)
let handle ~entity ~field =
  Digestif.SHA256.(
    to_hex (digest_string (entity ^ "\x00" ^ field)))
