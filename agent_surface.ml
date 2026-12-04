(* Midden.Agent_surface (interface/agent-surface): the DESCRIBE, WHY,
   CONFLICT and structured-refusal surface. Pure: the store, the log and
   the evaluator policy are handed in as values; nothing here does I/O, so
   an agent can ask "what exists" and "who wrote this and why" without
   touching Postgres, and every failure it can see has one shape. *)

type schema = {
  name : string;
  version : int;
  fields : Schema.field list;
  lens : (int * Schema.step list) option;
  sample : Csexp.t;
}

type projection = { name : string; columns : string list; lag : int }

type t = { schemas : schema list; projections : projection list }

(* A deterministic sample value: the same schema always samples the same
   document, so an agent can diff two DESCRIBE answers. *)
let sample_atom_of_type = function
  | Schema.String -> Csexp.Atom "sample"
  | Schema.Int -> Csexp.Atom "0"
  | Schema.Bool -> Csexp.Atom "false"
  | Schema.Time -> Csexp.Atom "1970-01-01T00:00:00Z"
  | Schema.Bytes -> Csexp.Atom ""
  | Schema.Any -> Csexp.Atom "sample"

let sample_value_of_type = function
  | Schema.Atom atom_type -> sample_atom_of_type atom_type
  | Schema.Ref target -> Csexp.Atom target
  | Schema.List atom_type -> Csexp.List [ sample_atom_of_type atom_type ]

(* The sample is a canonical record: one (field value) pair per declared
   field, in the byte order of the field names, so it is exactly what
   Midden.Schema.validate_document accepts under the schema it describes. *)
let sample_document (fields : Schema.field list) =
  let entries =
    List.map
      (fun (field : Schema.field) -> (field.name, sample_value_of_type field.typ))
      fields
  in
  let sorted =
    List.stable_sort
      (fun (left, _) (right, _) -> String.compare left right)
      entries
  in
  Csexp.List
    (List.map (fun (key, value) -> Csexp.List [ Csexp.Atom key; value ]) sorted)

let sort_fields (fields : Schema.field list) =
  List.stable_sort
    (fun (a : Schema.field) (b : Schema.field) -> String.compare a.name b.name)
    fields

let describe_schema (s : Schema.schema) =
  let fields = sort_fields s.fields in
  {
    name = s.name;
    version = s.version;
    fields;
    lens = s.lens;
    sample = sample_document fields;
  }

let describe ~schemas ~projections =
  let schemas =
    List.map describe_schema schemas
    |> List.stable_sort (fun (a : schema) (b : schema) ->
           match String.compare a.name b.name with
           | 0 -> Int.compare a.version b.version
           | cmp -> cmp)
  in
  let projections =
    List.stable_sort
      (fun (a : projection) (b : projection) -> String.compare a.name b.name)
      projections
  in
  { schemas; projections }

let render_schema (s : schema) =
  let form =
    Schema.to_csexp
      { Schema.name = s.name; version = s.version; fields = s.fields; lens = s.lens }
  in
  let lens =
    match s.lens with
    | None -> []
    | Some (previous, steps) ->
        [ Csexp.List
            [ Csexp.Atom "lens"; Csexp.Atom (string_of_int previous);
              Csexp.Atom (string_of_int (List.length steps)) ] ]
  in
  Csexp.List
    ([ Csexp.Atom "schema"; form ] @ lens
    @ [ Csexp.List [ Csexp.Atom "sample"; s.sample ] ])

let render_projection (p : projection) =
  Csexp.List
    [ Csexp.Atom "projection"; Csexp.Atom p.name;
      Csexp.List
        (Csexp.Atom "columns"
        :: List.map (fun column -> Csexp.Atom column) p.columns);
      Csexp.List [ Csexp.Atom "lag"; Csexp.Atom (string_of_int p.lag) ] ]

let to_csexp (t : t) =
  Csexp.List
    [ Csexp.Atom "describe";
      Csexp.List (Csexp.Atom "schemas" :: List.map render_schema t.schemas);
      Csexp.List
        (Csexp.Atom "projections" :: List.map render_projection t.projections) ]

type why = {
  seq : int;
  author : string;
  actor : string option;
  reason : string option;
  tx : string;
  head : string option;
}

let why_of_commit (commit : Log_commits.t) =
  {
    seq = commit.seq;
    author = commit.author;
    actor = commit.actor;
    reason = commit.reason;
    tx = commit.tx;
    head = commit.head;
  }

let why commits = List.map why_of_commit commits

let render_why (entry : why) =
  Csexp.List
    ([ Csexp.Atom "commit";
       Csexp.List [ Csexp.Atom "seq"; Csexp.Atom (string_of_int entry.seq) ];
       Csexp.List [ Csexp.Atom "author"; Csexp.Atom entry.author ] ]
    @ (match entry.actor with
      | None -> []
      | Some actor -> [ Csexp.List [ Csexp.Atom "actor"; Csexp.Atom actor ] ])
    @ (match entry.reason with
      | None -> []
      | Some reason -> [ Csexp.List [ Csexp.Atom "reason"; Csexp.Atom reason ] ])
    @ [ Csexp.List [ Csexp.Atom "tx"; Csexp.Atom entry.tx ] ]
    @ (match entry.head with
      | None -> []
      | Some head -> [ Csexp.List [ Csexp.Atom "head"; Csexp.Atom head ] ]))

let why_to_csexp entries =
  Csexp.List (Csexp.Atom "history" :: List.map render_why entries)

type refusal =
  | Conflict of { entity : string; current_head : string }
  | Validation of {
      schema : string;
      field : string;
      expected : Schema.field_type;
    }
  | Refused of string
  | Tier of {
      author : Evaluators.author;
      form : Evaluators.form;
      tier : Evaluators.tier;
    }

let conflict ~entity ~current_head = Conflict { entity; current_head }

let validation (s : Schema.schema) ~field ~expected =
  Validation { schema = s.name; field; expected }

let spelling_of_atom_type = function
  | Schema.String -> ":string"
  | Schema.Int -> ":int"
  | Schema.Bool -> ":bool"
  | Schema.Time -> ":time"
  | Schema.Bytes -> ":bytes"
  | Schema.Any -> ":any"

let spelling_of_field_type = function
  | Schema.Atom atom_type -> spelling_of_atom_type atom_type
  | Schema.Ref target -> Printf.sprintf ":ref %s" target
  | Schema.List atom_type ->
      Printf.sprintf ":list %s" (spelling_of_atom_type atom_type)

let contains_substring haystack needle =
  let length = String.length haystack and span = String.length needle in
  let rec scan at =
    at + span <= length
    && (String.equal (String.sub haystack at span) needle || scan (at + 1))
  in
  span = 0 || scan 0

(* The schema's own refusal message already names the field; this lifts it
   into the surface's shape, citing the schema and the field's type. *)
let offending_field (s : Schema.schema) message =
  List.find_opt
    (fun (field : Schema.field) ->
      contains_substring message (Printf.sprintf "%S" field.name))
    s.fields

(* A key the schema never declared has no expected type, so it is a plain
   refusal naming the field; only declared fields carry a Validation. *)
let field_of_schema (s : Schema.schema) name =
  List.find_opt (fun (field : Schema.field) -> String.equal field.name name) s.fields

let undeclared_key (s : Schema.schema) = function
  | Csexp.List entries ->
      List.find_map
        (function
          | Csexp.List [ Csexp.Atom key; _ ]
            when field_of_schema s key = None -> Some key
          | _ -> None)
        entries
  | _ -> None

let check_document (s : Schema.schema) document =
  match Schema.validate_document s document with
  | Ok canonical -> Ok canonical
  | Error error -> (
      let message = Schema.string_of_error error in
      match offending_field s message with
      | Some field -> Error (validation s ~field:field.name ~expected:field.typ)
      | None -> (
          match error with
          | Schema.Bad_document "document fields do not match the source schema" -> (
              match undeclared_key s document with
              | Some key ->
                  Error
                    (Refused
                       (Printf.sprintf "schema %S has no field %S" s.name key))
              | None -> Error (Refused message))
          | _ -> Error (Refused message)))

let permitted ~author ~form tier =
  match Evaluators.permitted ~author ~form tier with
  | Ok () -> Ok ()
  | Error (Evaluators.Tier_refused { author; form; tier }) ->
      Error (Tier { author; form; tier })
  | Error error -> Error (Refused (Evaluators.string_of_error error))

let refusal_to_csexp = function
  | Conflict { entity; current_head } ->
      Csexp.List
        [ Csexp.Atom "conflict";
          Csexp.List [ Csexp.Atom "entity"; Csexp.Atom entity ];
          Csexp.List [ Csexp.Atom "current-head"; Csexp.Atom current_head ] ]
  | Validation { schema; field; expected } ->
      Csexp.List
        [ Csexp.Atom "refusal"; Csexp.Atom "validation";
          Csexp.List [ Csexp.Atom "schema"; Csexp.Atom schema ];
          Csexp.List [ Csexp.Atom "field"; Csexp.Atom field ];
          Csexp.List
            [ Csexp.Atom "expected"; Csexp.Atom (spelling_of_field_type expected) ] ]
  | Refused detail -> Csexp.List [ Csexp.Atom "refusal"; Csexp.Atom detail ]
  | Tier { author; form; tier } ->
      Csexp.List
        [ Csexp.Atom "refusal"; Csexp.Atom "tier";
          Csexp.List
            [ Csexp.Atom "author"; Csexp.Atom (Evaluators.string_of_author author) ];
          Csexp.List
            [ Csexp.Atom "form"; Csexp.Atom (Evaluators.string_of_form form) ];
          Csexp.List
            [ Csexp.Atom "tier"; Csexp.Atom (Evaluators.string_of_tier tier) ] ]

let string_of_refusal = function
  | Conflict { entity; current_head } ->
      Printf.sprintf "conflict on %S: current head is %S" entity current_head
  | Validation { schema; field; expected } ->
      Printf.sprintf "refused by schema %S: field %S expects %s" schema field
        (spelling_of_field_type expected)
  | Refused detail -> Printf.sprintf "refused: %s" detail
  | Tier { author; form; tier } ->
      Printf.sprintf "%s-authored %s is not permitted on the %s tier"
        (Evaluators.string_of_author author)
        (Evaluators.string_of_form form)
        (Evaluators.string_of_tier tier)
