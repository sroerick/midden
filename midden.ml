let package_name = "midden"

(* Midden.Csexp (schema/encoding/csexp): the canonical encoder and decoder.

   One value type, two total operations:

     encode : t -> string
     decode : string -> (t, error) result

   [t] distinguishes atoms from lists and carries no inferred OCaml
   types; the schema layer decides what an atom means. Atoms are byte
   strings and list order is preserved, so encoding never reorders a
   list and never interprets a key or a number -- the schema layer owns
   canonical record order and refuses duplicate keys before it builds a
   value.

   The byte encoding is Rivest canonical s-expressions: an atom is its
   decimal length, a ':' and the bytes; a list is '(' elements ')'.
   Lengths carry no leading zeros. Decoding accepts exactly one byte
   string per value: there is no whitespace form, no trailing byte, no
   truncated atom, and no over-long length prefix. *)
module Csexp = struct
  type t = Atom of string | List of t list

  type error =
    | Empty_input
    | Unexpected_close_paren of int
    | Truncated_length_prefix of int
    | Invalid_length_prefix of int
    | Overlong_length_prefix of int
    | Truncated_atom of { offset : int; declared : int; available : int }
    | Unclosed_list of int
    | Trailing_bytes of int

  let string_of_error = function
    | Empty_input -> "empty input: expected exactly one csexp value"
    | Unexpected_close_paren offset ->
        Printf.sprintf "unexpected ')' at byte %d" offset
    | Truncated_length_prefix offset ->
        Printf.sprintf "truncated length prefix at byte %d" offset
    | Invalid_length_prefix offset ->
        Printf.sprintf "invalid length prefix at byte %d" offset
    | Overlong_length_prefix offset ->
        Printf.sprintf "over-long length prefix at byte %d" offset
    | Truncated_atom { offset; declared; available } ->
        Printf.sprintf "truncated atom at byte %d: declared %d byte(s), %d available"
          offset declared available
    | Unclosed_list offset -> Printf.sprintf "unclosed list opened at byte %d" offset
    | Trailing_bytes offset ->
        Printf.sprintf "trailing bytes at byte %d: expected exactly one value"
          offset

  let encode t =
    (* A list is emitted in the order it was built; atoms are written as
       their decimal byte length, ':' and their bytes. *)
    let buffer = Buffer.create 64 in
    let rec emit = function
      | Atom bytes ->
          Buffer.add_string buffer (string_of_int (String.length bytes));
          Buffer.add_char buffer ':';
          Buffer.add_string buffer bytes
      | List elements ->
          Buffer.add_char buffer '(';
          List.iter emit elements;
          Buffer.add_char buffer ')'
    in
    emit t;
    Buffer.contents buffer

  exception Parse_error of error

  let decode str =
    let len = String.length str in
    let fail error = raise (Parse_error error) in
    let is_digit c = c >= '0' && c <= '9' in
    (* Read a length prefix at [i] and return its value together with the
       index just past the ':'. Leading zeros, non-digits and values that
       cannot fit in the remaining input are refused here. *)
    let read_length i =
      if i >= len then fail (Truncated_length_prefix i);
      if not (is_digit str.[i]) then fail (Invalid_length_prefix i);
      let rec digits j acc first =
        if j < len && is_digit str.[j] then begin
          if first && str.[j] = '0' && j + 1 < len && is_digit str.[j + 1] then
            fail (Invalid_length_prefix i);
          let acc = (acc * 10) + (Char.code str.[j] - Char.code '0') in
          if acc > len - i then fail (Overlong_length_prefix i);
          digits (j + 1) acc false
        end
        else (j, acc)
      in
      let stop, value = digits i 0 true in
      if stop >= len then fail (Truncated_length_prefix i);
      if str.[stop] <> ':' then fail (Invalid_length_prefix i);
      (value, stop + 1)
    in
    let rec parse i =
      if i >= len then fail (Unclosed_list i);
      match str.[i] with
      | '(' ->
          let rec elements j acc =
            if j >= len then fail (Unclosed_list i);
            if str.[j] = ')' then (List (List.rev acc), j + 1)
            else
              let value, next = parse j in
              elements next (value :: acc)
          in
          elements (i + 1) []
      | ')' -> fail (Unexpected_close_paren i)
      | _ ->
          let declared, start = read_length i in
          if declared > len - start then
            fail (Truncated_atom { offset = i; declared; available = len - start });
          (Atom (String.sub str start declared), start + declared)
    in
    if len = 0 then Error Empty_input
    else
      match parse 0 with
      | value, next ->
          if next < len then Error (Trailing_bytes next) else Ok value
      | exception Parse_error error -> Error error
end

(* Midden.Record (schema/encoding/canonical-record): canonical records on
   top of [Csexp].

   A record is an association list of fields; each field is a key atom
   paired with one already-encoded value. [canonical] is the only record
   constructor: it sorts fields by the byte order of their keys and
   refuses a duplicate key with a structured error instead of silently
   choosing one of the values. The record is returned as a list of
   two-element lists, so the value goes through [Csexp.encode] unchanged
   apart from the ordering this function imposes.

   [integer] is the only integer constructor: canonical decimal, no
   leading zeros, and '-' only for a negative value. *)
module Record = struct
  type field = string * Csexp.t

  type error = Duplicate_key of string

  let string_of_error = function
    | Duplicate_key key -> Printf.sprintf "duplicate key %S" key

  (* Byte order of the key atoms: [String.compare] on OCaml strings is the
     lexicographic unsigned byte comparison, so equal keys end up
     adjacent and a single pass finds every duplicate. *)
  let compare_field (left, _) (right, _) = String.compare left right

  let canonical fields =
    let sorted = List.stable_sort compare_field fields in
    let rec first_duplicate = function
      | (left, _) :: ((right, _) :: _ as rest) ->
          if String.equal left right then Some left else first_duplicate rest
      | _ -> None
    in
    match first_duplicate sorted with
    | Some key -> Error (Duplicate_key key)
    | None ->
        Ok
          (Csexp.List
             (List.map
                (fun (key, value) -> Csexp.List [ Csexp.Atom key; value ])
                sorted))

  let integer value = Csexp.Atom (string_of_int value)
end

(* Midden.Schema (schema/declaration/form): the schema-form reader and
   validator.

   A schema is a value:

     (schema card
       (version 1)
       (fields
         (title :string)
         (lane :ref lane)
         (notes :string :optional)
         (owner-email :string :personal)))

   The name, the version form and the fields form are read in exactly
   that written order, exactly once; any other shape -- including a
   [from] lens form, which the lenses leaf extends the reader for -- is
   [Malformed]. The version is canonical decimal, so the only accepted
   spelling of a non-negative integer carries no sign and no leading
   zero; anything else is [Bad_version]. A field is
   (name type [argument] and zero or more modifiers), and the reader normalizes
   what it returns: fields sorted by the byte order of their names and
   modifiers in the order optional then personal. [to_csexp] normalizes
   a hand-built value the same way, so a value the reader produced
   round-trips: [of_csexp (to_csexp s) = Ok s]. *)
module Schema = struct
  type atom_type = String | Int | Bool | Time | Bytes | Any

  type field_type = Atom of atom_type | Ref of string | List of atom_type

  type modifier = Optional | Personal

  type field = { name : string; typ : field_type; modifiers : modifier list }

  type schema = { name : string; version : int; fields : field list }

  type error =
    | Malformed of string
    | Bad_version of string
    | Duplicate_field of string
    | Bad_type of string
    | Bad_modifier of string
    | Empty_fields

  let string_of_error = function
    | Malformed detail -> Printf.sprintf "malformed schema form: %s" detail
    | Bad_version atom ->
        Printf.sprintf "bad version %S: expected canonical decimal" atom
    | Duplicate_field name -> Printf.sprintf "duplicate field %S" name
    | Bad_type detail -> Printf.sprintf "bad field type %S" detail
    | Bad_modifier detail -> Printf.sprintf "bad field modifier %S" detail
    | Empty_fields -> "schema has no fields"

  let atom_type_of_spelling = function
    | ":string" -> Some String
    | ":int" -> Some Int
    | ":bool" -> Some Bool
    | ":time" -> Some Time
    | ":bytes" -> Some Bytes
    | ":any" -> Some Any
    | _ -> None

  let spelling_of_atom_type = function
    | String -> ":string"
    | Int -> ":int"
    | Bool -> ":bool"
    | Time -> ":time"
    | Bytes -> ":bytes"
    | Any -> ":any"

  let modifier_of_spelling = function
    | ":optional" -> Some Optional
    | ":personal" -> Some Personal
    | _ -> None

  let spelling_of_modifier = function
    | Optional -> ":optional"
    | Personal -> ":personal"

  (* Canonical decimal: 0 or a positive integer, no sign, no leading zero.
     The negative spelling is only produced by [to_csexp] for a hand-built
     value, and this reader refuses it. *)
  let parse_version atom =
    let len = String.length atom in
    let is_digit c = c >= '0' && c <= '9' in
    let rec all_digits i = i >= len || (is_digit atom.[i] && all_digits (i + 1)) in
    if len = 0 then Error (Bad_version atom)
    else if not (all_digits 0) then Error (Bad_version atom)
    else if len > 1 && atom.[0] = '0' then Error (Bad_version atom)
    else (
      (* The digits check above already excludes signs, separators and a
         leading zero, so the only remaining refusal is a value that does
         not fit in an [int]; it is a bad version, not an exception. *)
      match int_of_string_opt atom with
      | None -> Error (Bad_version atom)
      | Some version -> Ok version)

  let parse_modifiers rest =
    let rec go seen acc = function
      | [] -> Ok (List.rev acc)
      | Csexp.Atom spelling :: tl -> (
          match modifier_of_spelling spelling with
          | None -> Error (Bad_modifier spelling)
          | Some modifier ->
              if List.mem modifier seen then Error (Bad_modifier spelling)
              else go (modifier :: seen) (modifier :: acc) tl)
      | _ -> Error (Malformed "a modifier is written as an atom")
    in
    go [] [] rest

  let parse_field = function
    | Csexp.List (Csexp.Atom name :: Csexp.Atom type_spelling :: rest) ->
        if String.equal name "" then Error (Malformed "field name is empty")
        else if String.equal type_spelling ":ref" then (
          match rest with
          | Csexp.Atom target :: modifiers ->
              if String.equal target "" then
                Error (Malformed ":ref needs a non-empty schema name")
              else (
                match parse_modifiers modifiers with
                | Error _ as error -> error
                | Ok modifiers -> Ok { name; typ = Ref target; modifiers })
          | _ -> Error (Malformed ":ref needs a non-empty schema name"))
        else if String.equal type_spelling ":list" then (
          match rest with
          | Csexp.Atom element :: modifiers -> (
              match atom_type_of_spelling element with
              | None -> Error (Bad_type element)
              | Some atom_type -> (
                  match parse_modifiers modifiers with
                  | Error _ as error -> error
                  | Ok modifiers -> Ok { name; typ = List atom_type; modifiers }))
          | _ -> Error (Bad_type ":list needs exactly one atom type"))
        else (
          match atom_type_of_spelling type_spelling with
          | None -> Error (Bad_type type_spelling)
          | Some atom_type -> (
              match parse_modifiers rest with
              | Error _ as error -> error
              | Ok modifiers -> Ok { name; typ = Atom atom_type; modifiers }))
    | Csexp.List (Csexp.Atom "" :: _) -> Error (Malformed "field name is empty")
    | Csexp.List _ -> Error (Malformed "a field is an atom name and an atom type")
    | Csexp.Atom _ -> Error (Malformed "a field is a list")

  let compare_field (left : field) (right : field) =
    String.compare left.name right.name

  let normalize_modifiers modifiers =
    let has wanted = List.exists (fun modifier -> modifier = wanted) modifiers in
    let optional = if has Optional then [ Optional ] else [] in
    let personal = if has Personal then [ Personal ] else [] in
    optional @ personal

  let normalize_fields fields =
    List.stable_sort compare_field
      (List.map
         (fun field -> { field with modifiers = normalize_modifiers field.modifiers })
         fields)

  let first_duplicate fields =
    let rec go = function
      | (left : field) :: (right :: _ as rest) ->
          if String.equal left.name right.name then Some left.name else go rest
      | _ -> None
    in
    go fields

  let of_csexp = function
    | Csexp.List
        [ Csexp.Atom "schema"; Csexp.Atom name;
          Csexp.List [ Csexp.Atom "version"; Csexp.Atom version ];
          Csexp.List (Csexp.Atom "fields" :: field_forms) ] ->
        if String.equal name "" then Error (Malformed "schema name is empty")
        else (
          match parse_version version with
          | Error _ as error -> error
          | Ok version -> (
              let rec parse_fields acc = function
                | [] -> Ok (List.rev acc)
                | form :: rest -> (
                    match parse_field form with
                    | Error _ as error -> error
                    | Ok field -> parse_fields (field :: acc) rest)
              in
              match parse_fields [] field_forms with
              | Error _ as error -> error
              | Ok [] -> Error Empty_fields
              | Ok fields -> (
                  let fields = normalize_fields fields in
                  match first_duplicate fields with
                  | Some name -> Error (Duplicate_field name)
                  | None -> Ok { name; version; fields })))
    | _ ->
        Error
          (Malformed "expected (schema <name> (version <n>) (fields (<field> ...)))")

  let render_field field =
    let type_spelling, argument =
      match field.typ with
      | Atom atom_type -> (spelling_of_atom_type atom_type, [])
      | Ref target -> (":ref", [ Csexp.Atom target ])
      | List atom_type ->
          (":list", [ Csexp.Atom (spelling_of_atom_type atom_type) ])
    in
    Csexp.List
      (Csexp.Atom field.name :: Csexp.Atom type_spelling :: argument
      @ List.map
          (fun modifier -> Csexp.Atom (spelling_of_modifier modifier))
          field.modifiers)

  let to_csexp (schema : schema) =
    let fields = normalize_fields schema.fields in
    Csexp.List
      [ Csexp.Atom "schema"; Csexp.Atom schema.name;
        Csexp.List
          [ Csexp.Atom "version"; Csexp.Atom (string_of_int schema.version) ];
        Csexp.List (Csexp.Atom "fields" :: List.map render_field fields) ]
end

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
module Values = struct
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
    let address = hash bytes in
    if Table.mem address store then (address, store)
    else (address, Table.add address (kind, bytes) store)

  let get store address = Table.find_opt address store

  let mem store address = Table.mem address store
end
