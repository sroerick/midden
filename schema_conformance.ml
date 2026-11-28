(* Independent conformance suite for Midden.Schema
   (schema/declaration/form-tests).

   Like csexp-conformance and record-conformance this is black-box: every
   case goes through the public [Schema.of_csexp] / [Schema.to_csexp] pair,
   and where the bytes matter through [Csexp.encode]. It asserts error
   constructors, never message text. *)

open Midden

let failures = ref 0

let failf fmt =
  Printf.ksprintf
    (fun message ->
      incr failures;
      Printf.printf "schema-conformance: FAIL %s\n" message)
    fmt

let atom spelling = Csexp.Atom spelling
let form items = Csexp.List items
let show value = Printf.sprintf "%S" (Csexp.encode value)

(* The error constructors, not their message text. *)
let error_tag = function
  | Schema.Malformed _ -> "Malformed"
  | Schema.Bad_version _ -> "Bad_version"
  | Schema.Duplicate_field _ -> "Duplicate_field"
  | Schema.Bad_type _ -> "Bad_type"
  | Schema.Bad_modifier _ -> "Bad_modifier"
  | Schema.Empty_fields -> "Empty_fields"
  | Schema.Unsupported_step _ -> "Unsupported_step"
  | Schema.Lens_source _ -> "Lens_source"
  | Schema.Step_failed _ -> "Step_failed"
  | Schema.Bad_document _ -> "Bad_document"

let parse form = Schema.of_csexp form

let expect_refused label expected_tag form =
  match parse form with
  | Ok schema ->
      failf "%s was accepted; it re-encodes to %s" label
        (show (Schema.to_csexp schema))
  | Error error ->
      let actual = error_tag error in
      if actual <> expected_tag then
        failf "%s was refused with %s, expected %s" label actual expected_tag

let schema_with_version spelling =
  form
    [ atom "schema"; atom "s"; form [ atom "version"; atom spelling ];
      form [ atom "fields"; form [ atom "f"; atom ":string" ] ] ]

let fields_form fields = form (atom "fields" :: fields)

let schema_form name version fields =
  form
    [ atom "schema"; atom name;
      form [ atom "version"; atom version ];
      fields_form fields ]

(* The example from the schema declaration docs. *)
let card_schema =
  Schema.
    {
      name = "card";
      version = 1;
      lens = None;
      fields =
        [
          { name = "lane"; typ = Ref "lane"; modifiers = [] };
          { name = "notes"; typ = Atom String; modifiers = [ Optional ] };
          { name = "owner-email"; typ = Atom String; modifiers = [ Personal ] };
          { name = "title"; typ = Atom String; modifiers = [] };
        ];
    }

let check_card_example () =
  let card_form =
    form
      [ atom "schema"; atom "card";
        form [ atom "version"; atom "1" ];
        fields_form
          [
            form [ atom "title"; atom ":string" ];
            form [ atom "lane"; atom ":ref"; atom "lane" ];
            form [ atom "notes"; atom ":string"; atom ":optional" ];
            form [ atom "owner-email"; atom ":string"; atom ":personal" ];
          ] ]
  in
  match parse card_form with
  | Error error ->
      failf "the card example was refused with %s" (error_tag error)
  | Ok schema ->
      if schema <> card_schema then
        failf "the card example parsed to %s" (show (Schema.to_csexp schema));
      (* to_csexp then of_csexp yields the same schema value *)
      (match parse (Schema.to_csexp schema) with
      | Error error ->
          failf "the card example did not round-trip: %s" (error_tag error)
      | Ok again ->
          if again <> schema then
            failf "of_csexp (to_csexp card) changed the value to %s"
              (show (Schema.to_csexp again)))

(* Every atom type, and the two parameterized types, parse. *)
let check_types () =
  let atom_cases =
    [
      (":string", Schema.String);
      (":int", Schema.Int);
      (":bool", Schema.Bool);
      (":time", Schema.Time);
      (":bytes", Schema.Bytes);
      (":any", Schema.Any);
    ]
  in
  List.iter
    (fun (spelling, expected) ->
      match parse (schema_form "s" "1" [ form [ atom "f"; atom spelling ] ]) with
      | Error error -> failf "%s was refused with %s" spelling (error_tag error)
      | Ok { Schema.fields = [ { typ = Schema.Atom actual; _ } ]; _ } ->
          if actual <> expected then
            failf "%s parsed as a different atom type" spelling
      | Ok schema ->
          failf "%s parsed to %s" spelling (show (Schema.to_csexp schema)))
    atom_cases;
  (* :ref carries one schema name *)
  (match parse (schema_form "s" "1" [ form [ atom "f"; atom ":ref"; atom "lane" ] ]) with
  | Ok { Schema.fields = [ { typ = Schema.Ref target; _ } ]; _ } ->
      if not (String.equal target "lane") then
        failf ":ref parsed a different target %S" target
  | Ok schema -> failf ":ref parsed to %s" (show (Schema.to_csexp schema))
  | Error error -> failf ":ref was refused with %s" (error_tag error));
  (* :list carries one atom type *)
  (match parse (schema_form "s" "1" [ form [ atom "f"; atom ":list"; atom ":int" ] ]) with
  | Ok { Schema.fields = [ { typ = Schema.List Schema.Int; _ } ]; _ } -> ()
  | Ok schema -> failf ":list parsed to %s" (show (Schema.to_csexp schema))
  | Error error -> failf ":list was refused with %s" (error_tag error))

(* Fields supplied out of order serialize in byte-sorted name order, and
   modifiers serialize optional then personal whatever order they were
   written in. *)
let check_sorted_and_modifier_order () =
  let source =
    schema_form "card" "1"
      [
        form [ atom "title"; atom ":string"; atom ":optional" ];
        form [ atom "notes"; atom ":string"; atom ":personal"; atom ":optional" ];
        form [ atom "lane"; atom ":ref"; atom "lane" ];
      ]
  in
  let expected =
    form
      [ atom "schema"; atom "card";
        form [ atom "version"; atom "1" ];
        fields_form
          [
            form [ atom "lane"; atom ":ref"; atom "lane" ];
            form [ atom "notes"; atom ":string"; atom ":optional"; atom ":personal" ];
            form [ atom "title"; atom ":string"; atom ":optional" ];
          ] ]
  in
  match parse source with
  | Error error -> failf "an out-of-order schema was refused with %s" (error_tag error)
  | Ok schema ->
      let actual = Schema.to_csexp schema in
      if actual <> expected then
        failf "out-of-order fields encoded %s, expected %s" (show actual)
          (show expected)

(* to_csexp normalizes a hand-built unsorted value with duplicate modifiers
   exactly as the reader does, so the result still round-trips. *)
let check_normalizes_hand_built () =
  let hand_built =
    Schema.
      {
        name = "card";
        version = 1;
        lens = None;
        fields =
          [
            { name = "notes"; typ = Atom String;
              modifiers = [ Personal; Optional; Personal ] };
            { name = "lane"; typ = Ref "lane"; modifiers = [] };
            { name = "title"; typ = Atom String; modifiers = [ Optional; Optional ] };
          ];
      }
  in
  let expected_value =
    Schema.
      {
        name = "card";
        version = 1;
        lens = None;
        fields =
          [
            { name = "lane"; typ = Ref "lane"; modifiers = [] };
            { name = "notes"; typ = Atom String; modifiers = [ Optional; Personal ] };
            { name = "title"; typ = Atom String; modifiers = [ Optional ] };
          ];
      }
  in
  let expected =
    form
      [ atom "schema"; atom "card";
        form [ atom "version"; atom "1" ];
        fields_form
          [
            form [ atom "lane"; atom ":ref"; atom "lane" ];
            form [ atom "notes"; atom ":string"; atom ":optional"; atom ":personal" ];
            form [ atom "title"; atom ":string"; atom ":optional" ];
          ] ]
  in
  let actual = Schema.to_csexp hand_built in
  if actual <> expected then
    failf "a hand-built value encoded %s, expected %s" (show actual) (show expected)
  else
    match parse actual with
    | Error error ->
        failf "the normalized hand-built value was refused with %s"
          (error_tag error)
    | Ok round ->
        if round <> expected_value then
          failf "the normalized hand-built value round-tripped to %s"
            (show (Schema.to_csexp round))

(* A hand-built value renders its edges literally: a version below zero
   carries '-', and an empty name or :ref target renders as an empty atom.
   of_csexp then refuses each with its named constructor, so the reader
   remains the only thing that accepts a form. *)
let refuse_rendered label schema expected tag =
  let rendered = Schema.to_csexp schema in
  if rendered <> expected then
    failf "%s encoded %s, expected %s" label (show rendered) (show expected)
  else
    match parse rendered with
    | Error error ->
        let actual = error_tag error in
        if actual <> tag then
          failf "%s was refused with %s, expected %s" label actual tag
    | Ok _ -> failf "%s was accepted" label

let check_normalizes_hand_built_edges () =
  let field =
    { Schema.name = "f"; typ = Schema.Atom Schema.String; modifiers = [] }
  in
  let rendered_fields = fields_form [ form [ atom "f"; atom ":string" ] ] in
  refuse_rendered "a negative hand-built version"
    Schema.{ name = "card"; version = -1; lens = None; fields = [ field ] }
    (form
       [ atom "schema"; atom "card"; form [ atom "version"; atom "-1" ];
         rendered_fields ])
    "Bad_version";
  refuse_rendered "an empty hand-built name"
    Schema.{ name = ""; version = 1; lens = None; fields = [ field ] }
    (form
       [ atom "schema"; atom ""; form [ atom "version"; atom "1" ];
         rendered_fields ])
    "Malformed";
  refuse_rendered "an empty hand-built :ref target"
    Schema.
      { name = "card"; version = 1; lens = None;
        fields = [ { Schema.name = "f"; typ = Schema.Ref ""; modifiers = [] } ] }
    (form
       [ atom "schema"; atom "card"; form [ atom "version"; atom "1" ];
         fields_form [ form [ atom "f"; atom ":ref"; atom "" ] ] ])
    "Malformed"

(* version 0 parses; a sign or a leading zero does not. *)
let check_version () =
  (match parse (schema_with_version "0") with
  | Ok { Schema.version = 0; _ } -> ()
  | Ok schema -> failf "version 0 parsed as %d" schema.Schema.version
  | Error error -> failf "version 0 was refused with %s" (error_tag error));
  expect_refused "a negative version" "Bad_version" (schema_with_version "-1");
  expect_refused "a signed version" "Bad_version" (schema_with_version "+1");
  expect_refused "a leading-zero version" "Bad_version" (schema_with_version "01");
  expect_refused "an empty version" "Bad_version" (schema_with_version "")

(* Refusals: each names the constructor it must produce. *)
let check_refusals () =
  let field name type_spelling rest =
    form (atom name :: atom type_spelling :: rest)
  in
  expect_refused "duplicate field names" "Duplicate_field"
    (schema_form "s" "1"
       [ field "title" ":string" []; field "title" ":int" [] ]);
  expect_refused "an unknown type" "Bad_type"
    (schema_form "s" "1" [ field "f" ":number" [] ]);
  expect_refused "an unknown modifier" "Bad_modifier"
    (schema_form "s" "1" [ field "f" ":string" [ atom ":indexed" ] ]);
  expect_refused "a duplicate modifier" "Bad_modifier"
    (schema_form "s" "1" [ field "f" ":string" [ atom ":optional"; atom ":optional" ] ]);
  expect_refused "empty fields" "Empty_fields" (schema_form "s" "1" []);
  expect_refused ":list :ref" "Bad_type"
    (schema_form "s" "1" [ field "f" ":list" [ atom ":ref" ] ]);
  expect_refused ":list :list" "Bad_type"
    (schema_form "s" "1" [ field "f" ":list" [ atom ":list" ] ]);
  expect_refused "a :list without an element type" "Bad_type"
    (schema_form "s" "1" [ field "f" ":list" [] ]);
  (* malformed fields are refused, never coerced *)
  expect_refused "a bare-atom field" "Malformed" (schema_form "s" "1" [ atom "title" ]);
  expect_refused "an empty field name" "Malformed"
    (schema_form "s" "1" [ field "" ":string" [] ]);
  expect_refused "a field with only an atom type" "Malformed"
    (schema_form "s" "1" [ form [ atom "title" ] ]);
  expect_refused ":ref without a target" "Malformed"
    (schema_form "s" "1" [ field "f" ":ref" [] ]);
  expect_refused "an empty :ref target" "Malformed"
    (schema_form "s" "1" [ field "f" ":ref" [ atom "" ] ]);
  expect_refused "a modifier written as a list" "Malformed"
    (schema_form "s" "1"
       [ form [ atom "f"; atom ":string"; form [ atom ":optional" ] ] ]);
  expect_refused "a field that is a list of non-atoms" "Malformed"
    (schema_form "s" "1" [ form [ form [ atom "f" ]; atom ":string" ] ]);
  (* the top-level form is shape-checked, not coerced *)
  expect_refused "an empty schema name" "Malformed"
    (schema_form "" "1" [ field "f" ":string" [] ]);
  expect_refused "a (from ...) lens form" "Malformed"
    (form
       [ atom "schema"; atom "card"; form [ atom "from"; atom "card@1" ];
         fields_form [ field "f" ":string" [] ] ]);
  expect_refused "a (from ...) form beside version/fields" "Malformed"
    (form
       [ atom "schema"; atom "card";
         form [ atom "version"; atom "1" ];
         form [ atom "from"; atom "card@1" ];
         fields_form [ field "f" ":string" [] ] ]);
  expect_refused "a missing fields form" "Malformed"
    (form
       [ atom "schema"; atom "card"; form [ atom "version"; atom "1" ] ]);
  expect_refused "a missing version form" "Malformed"
    (form
       [ atom "schema"; atom "card";
         fields_form [ field "f" ":string" [] ] ]);
  expect_refused "version and fields out of written order" "Malformed"
    (form
       [ atom "schema"; atom "card";
         fields_form [ field "f" ":string" [] ];
         form [ atom "version"; atom "1" ] ]);
  expect_refused "a trailing extra form" "Malformed"
    (form
       [ atom "schema"; atom "card";
         form [ atom "version"; atom "1" ];
         fields_form [ field "f" ":string" [] ];
         form [ atom "extra"; atom "x" ] ]);
  expect_refused "a bare atom at the top level" "Malformed" (atom "schema");
  expect_refused "an empty form at the top level" "Malformed" (form []);
  expect_refused "a record-shaped top-level form" "Malformed"
    (form [ atom "card"; atom "1" ])

(* The write path's document check: canonical key order, exact field set,
   and values matching the declared types. *)
let check_validate_document () =
  let record entries =
    form (List.map (fun (key, value) -> form [ atom key; value ]) entries)
  in
  let valid =
    record
      [ ("lane", atom "lane-id"); ("notes", atom "first pass");
        ("owner-email", atom "a@b"); ("title", atom "Write tests") ]
  in
  (match Schema.validate_document card_schema valid with
  | Ok actual when actual = valid -> ()
  | Ok _ -> failf "validate_document changed a valid canonical record"
  | Error error ->
      failf "validate_document refused a valid record: %s"
        (Schema.string_of_error error));
  let expect_bad label document =
    match Schema.validate_document card_schema document with
    | Error (Schema.Bad_document _) -> ()
    | Error error ->
        failf "%s was refused with %s, expected Bad_document" label
          (Schema.string_of_error error)
    | Ok _ -> failf "%s was accepted" label
  in
  let valid_without_optional =
    record
      [ ("lane", atom "lane-id"); ("owner-email", atom "a@b");
        ("title", atom "Write tests") ]
  in
  (match Schema.validate_document card_schema valid_without_optional with
  | Ok actual when actual = valid_without_optional -> ()
  | Ok _ -> failf "validate_document changed a valid record with omitted optional field"
  | Error error ->
      failf "validate_document refused an omitted optional field: %s"
        (Schema.string_of_error error));
  expect_bad "an out-of-order record"
    (record
       [ ("notes", atom "first pass"); ("lane", atom "lane-id");
         ("owner-email", atom "a@b"); ("title", atom "Write tests") ]);
  expect_bad "a missing required field"
    (record
       [ ("lane", atom "lane-id"); ("owner-email", atom "a@b") ]);
  expect_bad "a list in a string field"
    (record
       [ ("lane", atom "lane-id"); ("notes", form [ atom "x" ]);
         ("owner-email", atom "a@b"); ("title", atom "Write tests") ])

let () =
  check_card_example ();
  check_validate_document ();
  check_types ();
  check_sorted_and_modifier_order ();
  check_normalizes_hand_built ();
  check_normalizes_hand_built_edges ();
  check_version ();
  check_refusals ();
  if !failures > 0 then begin
    Printf.printf "schema-conformance: %d failure(s)\n" !failures;
    exit 1
  end;
  Printf.printf "schema-conformance: ok\n"
