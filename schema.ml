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

(* Canonical decimal for an int64-backed :int column: an optional '-' for
   a negative value, no leading zero, no lone '-', and a value that fits
   PostgreSQL bigint (the default-view mapping). *)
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
      else Int64.of_string_opt atom <> None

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
        | Some Int ->
            if canonical_int default then Ok (Add (name, Int, default))
            else
              Error
                (Malformed
                   (Printf.sprintf
                      "add %S: %S is not canonical decimal" name default))
        | Some Bool ->
            if String.equal default "true" || String.equal default "false" then
              Ok (Add (name, Bool, default))
            else
              Error
                (Malformed
                   (Printf.sprintf "add %S: %S is not true or false" name default))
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

(* A document value must match its declared field type. Atom fields are
   canonical atoms; a list is a list whose elements match its declared
   atom type. :any accepts any value. *)
let value_matches_atom atom_type value =
  match (atom_type, value) with
  | (String | Time | Bytes), Csexp.Atom _ -> true
  | Int, Csexp.Atom atom -> canonical_int atom
  | Bool, Csexp.Atom ("true" | "false") -> true
  | Any, _ -> true
  | _ -> false

let value_matches_type typ value =
  match (typ, value) with
  | Atom atom_type, value -> value_matches_atom atom_type value
  | Ref _, Csexp.Atom target -> not (String.equal target "")
  | List atom_type, Csexp.List values ->
      List.for_all (fun value -> value_matches_atom atom_type value) values
  | List _, _ | Ref _, _ -> false

(* A document read under a schema is a canonical record: a list of
   (key value) pairs whose keys are exactly the schema's field names,
   each once, in canonical byte order, and whose values match the
   declared field types. [in_order] is false only for the intermediate
   record built by lens steps, which is canonicalized after every value
   has been checked. Anything else is refused, never coerced. *)
let is_optional_field (field : field) = List.mem Optional field.modifiers

let validate_entries ~in_order (schema : schema) entries =
  let keys = List.map fst entries in
  let sorted_keys = List.sort String.compare keys in
  let rec has_dup = function
    | a :: (b :: _ as rest) -> String.equal a b || has_dup rest
    | _ -> false
  in
  let schema_names = List.map (fun (f : field) -> f.name) schema.fields in
  let unknown = List.find_opt (fun k -> not (List.mem k schema_names)) keys in
  if has_dup sorted_keys then
    Error (Bad_document "document contains duplicate keys")
  else if unknown <> None then
    Error (Bad_document "document fields do not match the source schema")
  else if in_order && keys <> sorted_keys then
    Error (Bad_document "document keys are not in canonical byte order")
  else
    let rec check = function
      | [] -> Ok entries
      | (field : field) :: rest -> (
          match List.assoc_opt field.name entries with
          | None ->
              if is_optional_field field then check rest
              else Error (Bad_document (Printf.sprintf "field %S is missing" field.name))
          | Some value ->
              if value_matches_type field.typ value then check rest
              else
                Error
                  (Bad_document
                     (Printf.sprintf "field %S does not match its declared type"
                        field.name)))
    in
    check schema.fields

let record_of_document (schema : schema) = function
  | Csexp.List raw_entries ->
      let rec pairs acc = function
        | [] -> Ok (List.rev acc)
        | Csexp.List [ Csexp.Atom key; value ] :: rest ->
            pairs ((key, value) :: acc) rest
        | _ -> Error (Bad_document "a record is a list of (key value) pairs")
      in
      (match pairs [] raw_entries with
      | Error _ as error -> error
      | Ok entries -> validate_entries ~in_order:true schema entries)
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

(* The write path's document check: a valid document is the canonical
   record of the schema's fields. This is the one public validation
   entry point, so callers do not need to reproduce the record rules. *)
let validate_document (schema : schema) document =
  match record_of_document schema document with
  | Error _ as error -> error
  | Ok entries -> canonical_record entries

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

(* [lens_total source target] is the structural half of [apply_lens]: it
   checks the from clause and the field transformation without needing a
   document. Registration needs this check even when the schema has no
   rows yet, so a lens that could never produce the target fields is
   refused before it is stored. *)
let lens_total (source : schema) (target : schema) =
  match target.lens with
  | None ->
      Error
        (Lens_source
           (Printf.sprintf "schema %S has no from clause" target.name))
  | Some (previous, steps) ->
      if not (String.equal source.name target.name) then
        Error
          (Lens_source
             (Printf.sprintf "lens for %S cannot be applied to %S" target.name
                source.name))
      else if source.version <> previous then
        Error
          (Lens_source
             (Printf.sprintf "lens starts at version %d, source is version %d"
                previous source.version))
      else (
        match apply_steps (source.fields, []) steps with
        | Error _ as error -> error
        | Ok (fields, _) ->
            if fields = [] then
              Error (Step_failed "the lens leaves the record with no fields")
            else if normalize_fields fields <> normalize_fields target.fields then
              Error
                (Lens_source
                   (Printf.sprintf "the steps do not produce the fields of %S"
                      target.name))
            else Ok ())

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
                else (
                  match validate_entries ~in_order:false target entries with
                  | Error _ as error -> error
                  | Ok entries -> canonical_record entries)))
