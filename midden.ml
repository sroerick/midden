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

   The name, the version form, an optional [from] lens form and the
   fields form are read in exactly that written order, each exactly
   once; any other shape is [Malformed]. A [from] clause sits between
   the version and the fields forms, names the previous version in
   canonical decimal and carries the lens steps the lenses leaf
   defines. The version is canonical decimal, so the only accepted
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

  (* One step of a lens. v1 implements exactly these three; (wrap ...),
     (split ...) and (program ...) are a later reviewed extension. *)
  type step =
    | Rename of string * string
    | Add of string * atom_type * string
    | Drop of string

  (* A schema carries its own lens: the previous version it evolves from
     and the steps relating the two. A v1 schema has none. The clause is
     kept as written so [to_csexp] round-trips it. *)
  type schema = {
    name : string;
    version : int;
    fields : field list;
    lens : (int * step list) option;
  }

  type error =
    | Malformed of string
    | Bad_version of string
    | Duplicate_field of string
    | Bad_type of string
    | Bad_modifier of string
    | Empty_fields
    | Unsupported_step of string
    | Lens_source of string
    | Step_failed of string
    | Bad_document of string

  let string_of_error = function
    | Malformed detail -> Printf.sprintf "malformed schema form: %s" detail
    | Bad_version atom ->
        Printf.sprintf "bad version %S: expected canonical decimal" atom
    | Duplicate_field name -> Printf.sprintf "duplicate field %S" name
    | Bad_type detail -> Printf.sprintf "bad field type %S" detail
    | Bad_modifier detail -> Printf.sprintf "bad field modifier %S" detail
    | Empty_fields -> "schema has no fields"
    | Unsupported_step detail -> Printf.sprintf "unsupported lens step: %s" detail
    | Lens_source detail -> Printf.sprintf "lens does not apply: %s" detail
    | Step_failed detail -> Printf.sprintf "lens step failed: %s" detail
    | Bad_document detail -> Printf.sprintf "bad document: %s" detail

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

  (* [field_is name field] pins the record argument: [name] is a label
     shared with [schema], so an unannotated lambda would be read as a
     schema rather than a field. *)
  let field_is name (field : field) = String.equal field.name name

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

  let parse_step = function
    | Csexp.List [ Csexp.Atom "rename"; Csexp.Atom old_name; Csexp.Atom new_name ] ->
        if String.equal old_name "" || String.equal new_name "" then
          Error (Malformed "a rename step needs two non-empty field names")
        else Ok (Rename (old_name, new_name))
    | Csexp.List
        [ Csexp.Atom "add"; Csexp.Atom name; Csexp.Atom type_spelling;
          Csexp.Atom default ] ->
        if String.equal name "" then
          Error (Malformed "an add step needs a non-empty field name")
        else (
          match atom_type_of_spelling type_spelling with
          | None -> Error (Bad_type type_spelling)
          | Some String -> Ok (Add (name, String, default))
          | Some Int -> Ok (Add (name, Int, default))
          | Some Bool -> Ok (Add (name, Bool, default))
          | Some (Time | Bytes | Any) ->
              Error
                (Unsupported_step
                   (Printf.sprintf
                      "add %S %s: only :string, :int and :bool defaults are supported"
                      name type_spelling)))
    | Csexp.List [ Csexp.Atom "drop"; Csexp.Atom name ] ->
        if String.equal name "" then
          Error (Malformed "a drop step needs a non-empty field name")
        else Ok (Drop name)
    | Csexp.List (Csexp.Atom ("wrap" | "split" | "program" as keyword) :: _) ->
        Error (Unsupported_step (Printf.sprintf "(%s ...) is a later extension" keyword))
    | Csexp.List (Csexp.Atom ("rename" | "add" | "drop") :: _) ->
        Error (Malformed "a step is (rename <old> <new>), (add <name> <type> <default>) or (drop <name>)")
    | _ -> Error (Malformed "a lens step is a list")

  let parse_steps forms =
    let rec go acc = function
      | [] -> Ok (List.rev acc)
      | form :: rest -> (
          match parse_step form with
          | Error _ as error -> error
          | Ok step -> go (step :: acc) rest)
    in
    go [] forms

  (* (from <m> <step>...): [m] is the previous version in canonical
     decimal and names the version the steps start from. *)
  let parse_from = function
    | Csexp.List (Csexp.Atom "from" :: Csexp.Atom previous :: step_forms) -> (
        match parse_version previous with
        | Error _ ->
            Error
              (Malformed "a from clause names its previous version in canonical decimal")
        | Ok previous -> (
            match parse_steps step_forms with
            | Error _ as error -> error
            | Ok steps -> Ok (previous, steps)))
    | _ -> Error (Malformed "expected (from <previous-version> <step>...)")

  let expected_shape =
    "expected (schema <name> (version <n>) [(from <m> <step>...)] (fields (<field> ...)))"

  let of_csexp = function
    | Csexp.List
        (Csexp.Atom "schema" :: Csexp.Atom name ::
         Csexp.List [ Csexp.Atom "version"; Csexp.Atom version ] :: rest) ->
        if String.equal name "" then Error (Malformed "schema name is empty")
        else (
          match parse_version version with
          | Error _ as error -> error
          | Ok version -> (
              let from_form, rest =
                match rest with
                | (Csexp.List (Csexp.Atom "from" :: _) as form) :: tl -> (Some form, tl)
                | tl -> (None, tl)
              in
              let lens_and_fields =
                match (from_form, rest) with
                | None, [ Csexp.List (Csexp.Atom "fields" :: field_forms) ] ->
                    Ok (None, field_forms)
                | Some form, [ Csexp.List (Csexp.Atom "fields" :: field_forms) ] -> (
                    match parse_from form with
                    | Error _ as error -> error
                    | Ok lens -> Ok (Some lens, field_forms))
                | _ -> Error (Malformed expected_shape)
              in
              match lens_and_fields with
              | Error _ as error -> error
              | Ok (lens, field_forms) -> (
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
                      | Some duplicate -> Error (Duplicate_field duplicate)
                      | None -> Ok { name; version; fields; lens }))))
    | _ -> Error (Malformed expected_shape)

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

  (* A lens step renders back to the written form, in the order it was
     written, so [of_csexp] and [to_csexp] round-trip the from clause. *)
  let render_step = function
    | Rename (old_name, new_name) ->
        Csexp.List
          [ Csexp.Atom "rename"; Csexp.Atom old_name; Csexp.Atom new_name ]
    | Add (name, atom_type, default) ->
        Csexp.List
          [ Csexp.Atom "add"; Csexp.Atom name;
            Csexp.Atom (spelling_of_atom_type atom_type); Csexp.Atom default ]
    | Drop name -> Csexp.List [ Csexp.Atom "drop"; Csexp.Atom name ]

  let render_from (previous, steps) =
    Csexp.List
      (Csexp.Atom "from" :: Csexp.Atom (string_of_int previous)
      :: List.map render_step steps)

  let to_csexp (schema : schema) =
    let fields = normalize_fields schema.fields in
    Csexp.List
      ([ Csexp.Atom "schema"; Csexp.Atom schema.name;
         Csexp.List
           [ Csexp.Atom "version"; Csexp.Atom (string_of_int schema.version) ] ]
      @ (match schema.lens with None -> [] | Some lens -> [ render_from lens ])
      @ [ Csexp.List (Csexp.Atom "fields" :: List.map render_field fields) ])

  let lens_of_schema (schema : schema) = schema.lens

  (* Canonical decimal for an [int] default: an optional '-' for a
     negative value, no leading zero, no lone '-'. *)
  let canonical_int atom =
    let len = String.length atom in
    let is_digit c = c >= '0' && c <= '9' in
    if len = 0 then false
    else
      let start = if atom.[0] = '-' then 1 else 0 in
      if start >= len then false
      else
        let rec all_digits i =
          i >= len || (is_digit atom.[i] && all_digits (i + 1))
        in
        if not (all_digits start) then false
        else if len - start > 1 && atom.[start] = '0' then false
        else if start = 1 && len - start = 1 && atom.[start] = '0' then false
        else true

  (* A document read under a schema is a canonical record: a list of
     (key value) pairs whose keys are exactly the schema's field names,
     each once. Anything else is refused, never coerced. *)
  let record_of_document (schema : schema) = function
    | Csexp.List entries ->
        let rec pairs acc = function
          | [] -> Ok (List.rev acc)
          | Csexp.List [ Csexp.Atom key; value ] :: rest -> pairs ((key, value) :: acc) rest
          | _ -> Error (Bad_document "a record is a list of (key value) pairs")
        in
        (match pairs [] entries with
        | Error _ as error -> error
        | Ok entries ->
            let keys = List.sort String.compare (List.map fst entries) in
            let expected =
              List.sort String.compare
                (List.map (fun (field : field) -> field.name) schema.fields)
            in
            if keys <> expected then
              Error (Bad_document "document fields do not match the source schema")
            else Ok entries)
    | _ -> Error (Bad_document "a record is a list of (key value) pairs")

  let canonical_record entries =
    let sorted =
      List.stable_sort (fun (left, _) (right, _) -> String.compare left right) entries
    in
    let rec duplicate = function
      | (left, _) :: ((right, _) :: _ as rest) ->
          if String.equal left right then Some left else duplicate rest
      | _ -> None
    in
    match duplicate sorted with
    | Some key -> Error (Bad_document (Printf.sprintf "duplicate key %S" key))
    | None ->
        Ok
          (Csexp.List
             (List.map
                (fun (key, value) -> Csexp.List [ Csexp.Atom key; value ])
                sorted))

  (* One step applied to the field list and the document together. A step
     that names a field the source does not have, or that would collide
     with a field that already exists, does not apply. *)
  let apply_step (fields, entries) = function
    | Rename (old_name, new_name) -> (
        match List.find_opt (field_is old_name) fields with
        | None ->
            Error (Step_failed (Printf.sprintf "rename has no field %S" old_name))
        | Some _ ->
            if List.exists (field_is new_name) fields
            then Error (Step_failed (Printf.sprintf "rename to existing field %S" new_name))
            else
              let fields =
                List.map
                  (fun (field : field) ->
                    if field_is old_name field then { field with name = new_name }
                    else field)
                  fields
              in
              let entries =
                List.map
                  (fun (key, value) ->
                    if String.equal key old_name then (new_name, value) else (key, value))
                  entries
              in
              Ok (fields, entries))
    | Add (name, atom_type, default) ->
        if List.exists (field_is name) fields then
          Error (Step_failed (Printf.sprintf "add to existing field %S" name))
        else
          let default_value =
            match atom_type with
            | String -> Ok default
            | Int ->
                if canonical_int default then Ok default
                else Error (Step_failed (Printf.sprintf "add %S: %S is not canonical decimal" name default))
            | Bool ->
                if String.equal default "true" || String.equal default "false" then
                  Ok default
                else
                  Error (Step_failed (Printf.sprintf "add %S: %S is not true or false" name default))
            | Time | Bytes | Any ->
                Error
                  (Unsupported_step
                     (Printf.sprintf "add %S: only :string, :int and :bool defaults are supported" name))
          in
          (match default_value with
          | Error _ as error -> error
          | Ok default ->
              Ok
                ( { name; typ = Atom atom_type; modifiers = [] } :: fields,
                  (name, Csexp.Atom default) :: entries ))
    | Drop name ->
        if List.exists (field_is name) fields then
          Ok
            ( List.filter (fun (field : field) -> not (field_is name field)) fields,
              List.filter (fun (key, _) -> not (String.equal key name)) entries )
        else Error (Step_failed (Printf.sprintf "drop has no field %S" name))

  let apply_steps (fields, entries) steps =
    let rec go state = function
      | [] -> Ok state
      | step :: rest -> (
          match apply_step state step with
          | Error _ as error -> error
          | Ok state -> go state rest)
    in
    go (fields, entries) steps

  (* [apply_lens source target document] walks the target's from clause
     forward from [source] over one canonical record. The source must be
     the schema the clause names, every step must apply, and the steps
     must land exactly on the target's fields; the result is a canonical
     record under the target. Nothing is coerced. *)
  let apply_lens (source : schema) (target : schema) document =
    match target.lens with
    | None ->
        Error
          (Lens_source
             (Printf.sprintf "schema %S has no from clause" target.name))
    | Some (previous, steps) ->
        if not (String.equal source.name target.name) then
          Error
            (Lens_source
               (Printf.sprintf "lens for %S cannot be applied to %S" target.name source.name))
        else if source.version <> previous then
          Error
            (Lens_source
               (Printf.sprintf "lens starts at version %d, source is version %d" previous
                  source.version))
        else (
          match record_of_document source document with
          | Error _ as error -> error
          | Ok entries -> (
              match apply_steps (source.fields, entries) steps with
              | Error _ as error -> error
              | Ok (fields, entries) ->
                  if fields = [] then
                    Error (Step_failed "the lens leaves the record with no fields")
                  else if normalize_fields fields <> normalize_fields target.fields then
                    Error
                      (Lens_source
                         (Printf.sprintf "the steps do not produce the fields of %S"
                            target.name))
                  else canonical_record entries))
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
