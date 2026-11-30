(* Independent conformance suite for Midden.Default_views
   (spec.midden.borg.projections#projections/default-views). Black-box:
   schemas are read through Midden.Schema and columns are inspected through
   the public column_plan surface only. *)

open Midden

let failures = ref 0

let failf fmt =
  Printf.ksprintf
    (fun message ->
      incr failures;
      Printf.printf "default-views-conformance: FAIL %s\n" message)
    fmt

let atom value = Csexp.Atom value
let form values = Csexp.List values

let field name typ rest = form (atom name :: atom typ :: rest)

let schema fields =
  form
    [ atom "schema"; atom "card"; form [ atom "version"; atom "1" ];
      form (atom "fields" :: fields) ]

let parse label value =
  match Schema.of_csexp value with
  | Ok schema -> schema
  | Error error ->
      failf "%s was refused: %s" label (Schema.string_of_error error);
      exit 1

let plan label schema =
  match Default_views.column_plan schema with
  | Ok columns -> columns
  | Error error ->
      failf "%s was refused: %s" label
        (Default_views.string_of_error error);
      exit 1

let expect_columns label columns expected =
  let actual =
    List.map
      (fun (column : Default_views.column) ->
        (column.name, Default_views.string_of_sql_type column.typ,
         column.nullable))
      columns
  in
  if actual <> expected then
    failf "%s: columns are %s" label
      (String.concat "; "
         (List.map
            (fun (name, typ, nullable) ->
              Printf.sprintf "%s:%s%s" name typ
                (if nullable then "?" else ""))
            actual))

let check_mapping () =
  let schema =
    parse "the mapping schema"
      (schema
         [ field "a" ":string" []; field "b" ":int" [];
           field "c" ":bool" []; field "d" ":time" [];
           field "e" ":bytes" []; field "f" ":ref" [ atom "lane" ];
           field "g" ":list" [ atom ":int" ];
           field "h" ":list" [ atom ":any" ];
           field "i" ":any" []; field "j" ":string" [ atom ":optional" ];
           field "k" ":string" [ atom ":personal" ] ])
  in
  expect_columns "the type mapping" (plan "the mapping schema" schema)
    [ ("a", "text", false); ("b", "bigint", false);
      ("c", "boolean", false); ("d", "timestamptz", false);
      ("e", "bytea", false); ("f", "uuid", false);
      ("g", "bigint[]", false); ("h", "jsonb", false);
      ("i", "jsonb", false); ("j", "text", true);
      ("entity", "uuid", false); ("seq", "bigint", false);
      ("author", "text", false); ("at", "timestamptz", false) ]

let check_personal_omitted_before_clash () =
  let schema =
    parse "the personal metadata-name schema"
      (schema [ field "at" ":string" [ atom ":personal" ] ])
  in
  expect_columns "personal at" (plan "personal at" schema)
    [ ("entity", "uuid", false); ("seq", "bigint", false);
      ("author", "text", false); ("at", "timestamptz", false) ]

let check_clash () =
  List.iter
    (fun name ->
      let schema =
        parse ("the " ^ name ^ " clash schema")
          (schema [ field "a" ":string" []; field name ":string" [] ])
      in
      match Default_views.column_plan schema with
      | Ok _ -> failf "a projected field named %S did not clash" name
      | Error (Default_views.Clash reported) ->
          if reported <> name then
            failf "a %S clash reported %S" name reported)
    [ "entity"; "seq"; "author"; "at" ]

let check_empty_schema () =
  (* Schema.of_csexp refuses an empty field list, so this only tests that
     a public schema value cannot be turned into a view with no fields. *)
  match
    Default_views.column_plan
      { Schema.name = "card"; version = 1; fields = []; lens = None }
  with
  | Ok columns ->
      expect_columns "the empty schema" columns
        [ ("entity", "uuid", false); ("seq", "bigint", false);
          ("author", "text", false); ("at", "timestamptz", false) ]
  | Error error ->
      failf "an empty hand-built schema was refused: %s"
        (Default_views.string_of_error error)

(* The array spelling comes from the element type: :list :string is text[]. *)
let check_array_spelling () =
  let value =
    parse "the array schema"
      (schema [ field "tags" ":list" [ atom ":string" ] ])
  in
  expect_columns "an array of text" (plan "the array schema" value)
    [ ("tags", "text[]", false); ("entity", "uuid", false);
      ("seq", "bigint", false); ("author", "text", false);
      ("at", "timestamptz", false) ]

let hand_built fields =
  { Schema.name = "card"; version = 1; fields; lens = None }

let plain name = { Schema.name; typ = Schema.Atom Schema.String; modifiers = [] }

(* The refusal names the first clashing field in the schema's own order, not
   the alphabetically first one: a hand-built schema keeps its written order,
   which the schema reader would otherwise normalize. *)
let check_first_clash_in_order () =
  match Default_views.column_plan (hand_built [ plain "seq"; plain "author" ]) with
  | Ok _ -> failf "two projected metadata names did not clash"
  | Error (Default_views.Clash reported) ->
      if reported <> "seq" then
        failf "the first clashing field reported %S, expected %S" reported "seq";
      let rendered = Default_views.string_of_error (Default_views.Clash "seq") in
      if rendered = "" then failf "the clash error rendered no field name"

(* The array spelling follows every atom type, not just :string. *)
let check_array_of_bool () =
  let value =
    parse "the bool array schema"
      (schema [ field "flags" ":list" [ atom ":bool" ] ])
  in
  expect_columns "an array of bool" (plan "the bool array schema" value)
    [ ("flags", "boolean[]", false); ("entity", "uuid", false);
      ("seq", "bigint", false); ("author", "text", false);
      ("at", "timestamptz", false) ]

let () =
  check_mapping ();
  check_personal_omitted_before_clash ();
  check_clash ();
  check_empty_schema ();
  check_array_spelling ();
  check_first_clash_in_order ();
  check_array_of_bool ();
  if !failures > 0 then begin
    Printf.printf "default-views-conformance: %d failure(s)\n" !failures;
    exit 1
  end;
  Printf.printf "default-views-conformance: ok\n"
