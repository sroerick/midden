(* Midden.Default_views
   (spec.midden.borg.projections#projections/default-views): the column
   plan of the default view every registered schema gets for free.

   This is the pure part of writing the table: one column per projected
   field, in the schema's own order, then the metadata columns the store
   fills in. The module never writes DDL, names a table or swaps
   anything; the store does that. *)

type sql_type =
  | Text
  | Bigint
  | Boolean
  | Timestamptz
  | Bytea
  | Uuid
  | Jsonb
  | Array of sql_type

type column = { name : string; typ : sql_type; nullable : bool }

type error = Clash of string

let rec string_of_sql_type = function
  | Text -> "text"
  | Bigint -> "bigint"
  | Boolean -> "boolean"
  | Timestamptz -> "timestamptz"
  | Bytea -> "bytea"
  | Uuid -> "uuid"
  | Jsonb -> "jsonb"
  | Array element -> Printf.sprintf "%s[]" (string_of_sql_type element)

let string_of_error = function
  | Clash name ->
      Printf.sprintf
        "field %S clashes with a default-view metadata column (entity, seq, author, at)"
        name

let sql_type_of_atom = function
  | Schema.String -> Text
  | Schema.Int -> Bigint
  | Schema.Bool -> Boolean
  | Schema.Time -> Timestamptz
  | Schema.Bytes -> Bytea
  | Schema.Any -> Jsonb

let sql_type_of_field_type = function
  | Schema.Atom atom_type -> sql_type_of_atom atom_type
  | Schema.Ref _ -> Uuid
  | Schema.List Schema.Any -> Jsonb
  | Schema.List atom_type -> Array (sql_type_of_atom atom_type)

let is_personal (field : Schema.field) =
  List.mem Schema.Personal field.modifiers

let is_optional (field : Schema.field) =
  List.mem Schema.Optional field.modifiers

let is_metadata_name name =
  List.mem name [ "entity"; "seq"; "author"; "at" ]

let column_of_field (field : Schema.field) =
  {
    name = field.Schema.name;
    typ = sql_type_of_field_type field.Schema.typ;
    nullable = is_optional field;
  }

(* The metadata columns every default view carries, appended in this
   order and never nullable. *)
let metadata_columns =
  [
    { name = "entity"; typ = Uuid; nullable = false };
    { name = "seq"; typ = Bigint; nullable = false };
    { name = "author"; typ = Text; nullable = false };
    { name = "at"; typ = Timestamptz; nullable = false };
  ]

(* [column_plan schema] projects one column per non-personal field, in
   the schema's own order, then appends the metadata columns. A
   projected field that would shadow a metadata name is the one refusal;
   the :personal omission happens first, so a personal field of that
   name cannot clash. *)
let column_plan (schema : Schema.schema) =
  let projected =
    List.filter (fun field -> not (is_personal field)) schema.Schema.fields
  in
  match List.find_opt (fun (field : Schema.field) -> is_metadata_name field.name) projected with
  | Some field -> Error (Clash field.Schema.name)
  | None ->
      Ok (List.map column_of_field projected @ metadata_columns)
