(* Independent conformance suite for the schema lens surface
   (spec.midden.borg.schema#schema/lenses-tests).

   Like schema-conformance this is black-box: schemas are built and read
   through [Schema.of_csexp] / [Schema.to_csexp], a lens is inspected
   through [Schema.lens_of_schema] and applied through
   [Schema.apply_lens]. It asserts error constructors, never message
   text. *)

open Midden

let failures = ref 0

let failf fmt =
  Printf.ksprintf
    (fun message ->
      incr failures;
      Printf.printf "lens-conformance: FAIL %s\n" message)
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

let field name type_spelling rest =
  form (atom name :: atom type_spelling :: rest)

let fields_form fields = form (atom "fields" :: fields)

let from_form previous steps = form (atom "from" :: atom previous :: steps)

(* The from clause sits between the version and the fields forms. *)
let schema_form ?from name version fields =
  let clause = match from with None -> [] | Some from -> [ from ] in
  form
    ([ atom "schema"; atom name; form [ atom "version"; atom version ] ]
    @ clause @ [ fields_form fields ])

(* A canonical record, written in the byte order of its keys. *)
let record entries =
  form (List.map (fun (key, value) -> form [ atom key; atom value ]) entries)

let expect_parse_refused label expected_tag schema_form =
  match Schema.of_csexp schema_form with
  | Ok schema ->
      failf "%s was accepted; it encodes to %s" label
        (show (Schema.to_csexp schema))
  | Error error ->
      let actual = error_tag error in
      if actual <> expected_tag then
        failf "%s was refused with %s, expected %s" label actual expected_tag

let parse_pair label source_form target_form =
  match (Schema.of_csexp source_form, Schema.of_csexp target_form) with
  | Error error, _ ->
      failf "%s: the source schema was refused with %s" label (error_tag error);
      None
  | _, Error error ->
      failf "%s: the target schema was refused with %s" label (error_tag error);
      None
  | Ok source, Ok target -> Some (source, target)

let expect_lens_ok label source_form target_form document expected =
  match parse_pair label source_form target_form with
  | None -> ()
  | Some (source, target) -> (
      match Schema.apply_lens source target document with
      | Error error ->
          failf "%s: the lens was refused with %s" label (error_tag error)
      | Ok actual ->
          if actual <> expected then
            failf "%s: the lens produced %s, expected %s" label (show actual)
              (show expected))

let expect_lens_refused label source_form target_form document expected_tag =
  match parse_pair label source_form target_form with
  | None -> ()
  | Some (source, target) -> (
      match Schema.apply_lens source target document with
      | Ok actual -> failf "%s was applied; it produced %s" label (show actual)
      | Error error ->
          let actual = error_tag error in
          if actual <> expected_tag then
            failf "%s was refused with %s, expected %s" label actual expected_tag)

(* The card example: v1 is the schema declaration's card, v2 renames
   title to name, adds a canonical :int default and drops notes. *)
let card_v1_form =
  schema_form "card" "1"
    [ field "lane" ":ref" [ atom "lane" ];
      field "notes" ":string" [ atom ":optional" ];
      field "owner-email" ":string" [ atom ":personal" ];
      field "title" ":string" [] ]

let card_v2_form =
  form
    [ atom "schema"; atom "card";
      form [ atom "version"; atom "2" ];
      from_form "1"
        [ form [ atom "rename"; atom "title"; atom "name" ];
          form [ atom "add"; atom "priority"; atom ":int"; atom "0" ];
          form [ atom "drop"; atom "notes" ] ];
      fields_form
        [ field "lane" ":ref" [ atom "lane" ];
          field "name" ":string" [];
          field "owner-email" ":string" [ atom ":personal" ];
          field "priority" ":int" [] ] ]

let card_v1_document =
  record
    [ ("lane", "todo"); ("notes", "first pass");
      ("owner-email", "a@b"); ("title", "Write tests") ]

let check_card_lens () =
  match Schema.of_csexp card_v2_form with
  | Error error -> failf "the card v2 schema was refused with %s" (error_tag error)
  | Ok schema ->
      (match Schema.lens_of_schema schema with
      | Some
          ( 1,
            [ Schema.Rename ("title", "name");
              Schema.Add ("priority", Schema.Int, "0");
              Schema.Drop "notes" ] ) ->
          ()
      | Some (previous, steps) ->
          failf "the card lens parsed as from %d with %d step(s)" previous
            (List.length steps)
      | None -> failf "the card v2 schema lost its from clause");
      let encoded = Schema.to_csexp schema in
      if encoded <> card_v2_form then
        failf "the card lens encoded %s, expected %s" (show encoded)
          (show card_v2_form)
      else (
        match Schema.of_csexp encoded with
        | Ok round when round = schema -> ()
        | Ok _ -> failf "the card lens round-tripped to a different value"
        | Error error ->
            failf "the round-tripped lens was refused with %s" (error_tag error))

let check_card_apply () =
  expect_lens_ok "the card v1 to v2 example" card_v1_form card_v2_form
    card_v1_document
    (record
       [ ("lane", "todo"); ("name", "Write tests");
         ("owner-email", "a@b"); ("priority", "0") ])

(* rename maps the old name to the new one, keeping the type and the
   modifiers; the old name is gone from the result. *)
let rename_source =
  schema_form "account" "1"
    [ field "owner-email" ":string" [ atom ":personal" ];
      field "title" ":string" [] ]

let rename_step =
  form [ atom "rename"; atom "owner-email"; atom "email" ]

let rename_document = record [ ("owner-email", "a@b"); ("title", "Write tests") ]

let check_rename () =
  expect_lens_ok "rename keeps the old field's type and modifiers" rename_source
    (schema_form ~from:(from_form "1" [ rename_step ]) "account" "2"
       [ field "email" ":string" [ atom ":personal" ];
         field "title" ":string" [] ])
    rename_document
    (record [ ("email", "a@b"); ("title", "Write tests") ]);
  (* a rename that loses the :personal modifier does not produce the
     target fields, so it is refused rather than coerced *)
  expect_lens_refused "a rename that loses a modifier" rename_source
    (schema_form ~from:(from_form "1" [ rename_step ]) "account" "2"
       [ field "email" ":string" []; field "title" ":string" [] ])
    rename_document "Lens_source"

let add_source = schema_form "note" "1" [ field "title" ":string" [] ]

let add_target steps fields =
  schema_form ~from:(from_form "1" steps) "note" "2" fields

let check_add () =
  expect_lens_ok "add a canonical :int default" add_source
    (add_target
       [ form [ atom "add"; atom "priority"; atom ":int"; atom "0" ] ]
       [ field "priority" ":int" []; field "title" ":string" [] ])
    (record [ ("title", "Write tests") ])
    (record [ ("priority", "0"); ("title", "Write tests") ]);
  expect_lens_ok "add a canonical negative :int default" add_source
    (add_target
       [ form [ atom "add"; atom "delta"; atom ":int"; atom "-1" ] ]
       [ field "delta" ":int" []; field "title" ":string" [] ])
    (record [ ("title", "Write tests") ])
    (record [ ("delta", "-1"); ("title", "Write tests") ]);
  expect_lens_ok "add a :bool true default" add_source
    (add_target
       [ form [ atom "add"; atom "done"; atom ":bool"; atom "true" ] ]
       [ field "done" ":bool" []; field "title" ":string" [] ])
    (record [ ("title", "Write tests") ])
    (record [ ("done", "true"); ("title", "Write tests") ]);
  expect_lens_ok "add a :bool false default" add_source
    (add_target
       [ form [ atom "add"; atom "done"; atom ":bool"; atom "false" ] ]
       [ field "done" ":bool" []; field "title" ":string" [] ])
    (record [ ("title", "Write tests") ])
    (record [ ("done", "false"); ("title", "Write tests") ]);
  expect_lens_ok "add a :string default verbatim" add_source
    (add_target
       [ form [ atom "add"; atom "owner"; atom ":string"; atom "a@b" ] ]
       [ field "owner" ":string" []; field "title" ":string" [] ])
    (record [ ("title", "Write tests") ])
    (record [ ("owner", "a@b"); ("title", "Write tests") ])

let order_source =
  schema_form "order" "1"
    [ field "a" ":string" []; field "b" ":string" [] ]

let check_drop () =
  expect_lens_ok "drop removes the field" order_source
    (schema_form ~from:(from_form "1" [ form [ atom "drop"; atom "b" ] ])
       "order" "2" [ field "a" ":string" [] ])
    (record [ ("a", "kept"); ("b", "dropped") ])
    (record [ ("a", "kept") ])

(* drop then add of the same name only lands on the target fields when
   the steps run in the order they were written. *)
let check_order () =
  expect_lens_ok "steps run in written order" order_source
    (schema_form
       ~from:
         (from_form "1"
            [ form [ atom "drop"; atom "b" ];
              form [ atom "add"; atom "b"; atom ":string"; atom "fresh" ] ])
       "order" "2"
       [ field "a" ":string" []; field "b" ":string" [] ])
    (record [ ("a", "kept"); ("b", "stale") ])
    (record [ ("a", "kept"); ("b", "fresh") ]);
  expect_lens_refused "the same steps out of written order" order_source
    (schema_form
       ~from:
         (from_form "1"
            [ form [ atom "add"; atom "b"; atom ":string"; atom "fresh" ];
              form [ atom "drop"; atom "b" ] ])
       "order" "2"
       [ field "a" ":string" []; field "b" ":string" [] ])
    (record [ ("a", "kept"); ("b", "stale") ]) "Step_failed"

let check_source_lens () =
  (* the source must be the version the from clause names *)
  expect_lens_refused "a source that is not the named previous version"
    (schema_form "order" "2"
       [ field "a" ":string" []; field "b" ":string" [] ])
    (schema_form ~from:(from_form "1" [ form [ atom "drop"; atom "b" ] ])
       "order" "3" [ field "a" ":string" [] ])
    (record [ ("a", "kept"); ("b", "dropped") ]) "Lens_source";
  (* a target with no from clause has no lens to apply *)
  expect_lens_refused "a target with no from clause" order_source
    (schema_form "order" "2" [ field "a" ":string" []; field "b" ":string" [] ])
    (record [ ("a", "kept"); ("b", "kept") ]) "Lens_source"

(* lens_total is the document-free check registration uses before any
   row exists: it must accept exactly the lenses apply_lens would accept
   structurally, and refuse the rest with the same constructors. *)
let expect_total label source_form target_form expected =
  match parse_pair label source_form target_form with
  | None -> ()
  | Some (source, target) -> (
      match Schema.lens_total source target with
      | Ok () -> (
          match expected with
          | None -> ()
          | Some tag -> failf "%s was accepted, expected %s" label tag)
      | Error error -> (
          match expected with
          | Some tag ->
              let actual = error_tag error in
              if actual <> tag then
                failf "%s was refused with %s, expected %s" label actual tag
          | None ->
              failf "%s was refused with %s" label (error_tag error)))

let check_lens_total () =
  expect_total "the card v1 to v2 lens is total" card_v1_form card_v2_form None;
  expect_total "a source that is not the named previous version"
    (schema_form "order" "2"
       [ field "a" ":string" []; field "b" ":string" [] ])
    (schema_form ~from:(from_form "1" [ form [ atom "drop"; atom "b" ] ])
       "order" "3" [ field "a" ":string" [] ])
    (Some "Lens_source");
  expect_total "a target with no from clause" order_source
    (schema_form "order" "2" [ field "a" ":string" []; field "b" ":string" [] ])
    (Some "Lens_source");
  expect_total "a lens for another name" order_source
    (schema_form ~from:(from_form "1" [ form [ atom "drop"; atom "b" ] ])
       "other" "2" [ field "a" ":string" [] ])
    (Some "Lens_source");
  expect_total "steps that lose a modifier" rename_source
    (schema_form ~from:(from_form "1" [ rename_step ]) "account" "2"
       [ field "email" ":string" []; field "title" ":string" [] ])
    (Some "Lens_source");
  expect_total "a drop of a missing field" order_source
    (schema_form ~from:(from_form "1" [ form [ atom "drop"; atom "zzz" ] ])
       "order" "2"
       [ field "a" ":string" []; field "b" ":string" [] ])
    (Some "Step_failed")

let check_step_refusals () =
  let target steps fields =
    schema_form ~from:(from_form "1" steps) "order" "2" fields
  in
  let both = [ field "a" ":string" []; field "b" ":string" [] ] in
  let document = record [ ("a", "kept"); ("b", "kept") ] in
  expect_lens_refused "rename to an existing name" order_source
    (target [ form [ atom "rename"; atom "a"; atom "b" ] ] both)
    document "Step_failed";
  expect_lens_refused "add a duplicate name" order_source
    (target [ form [ atom "add"; atom "a"; atom ":string"; atom "x" ] ] both)
    document "Step_failed";
  expect_lens_refused "drop a missing name" order_source
    (target [ form [ atom "drop"; atom "zzz" ] ] both)
    document "Step_failed";
  expect_parse_refused "a non-canonical :int default" "Malformed"
    (target
       [ form [ atom "add"; atom "p"; atom ":int"; atom "01" ] ]
       (both @ [ field "p" ":int" [] ]));
  expect_parse_refused "a signed :int default" "Malformed"
    (target
       [ form [ atom "add"; atom "p"; atom ":int"; atom "+1" ] ]
       (both @ [ field "p" ":int" [] ]));
  expect_parse_refused "a negative-zero :int default" "Malformed"
    (target
       [ form [ atom "add"; atom "p"; atom ":int"; atom "-0" ] ]
       (both @ [ field "p" ":int" [] ]));
  expect_parse_refused "a :bool default that is not true or false" "Malformed"
    (target
       [ form [ atom "add"; atom "p"; atom ":bool"; atom "yes" ] ]
       (both @ [ field "p" ":bool" [] ]));
  (* only :string, :int and :bool defaults are supported *)
  List.iter
    (fun spelling ->
      expect_parse_refused
        ("an add " ^ spelling ^ " default")
        "Unsupported_step"
        (target
           [ form [ atom "add"; atom "p"; atom spelling; atom "x" ] ]
           (both @ [ field "p" spelling [] ])))
    [ ":time"; ":bytes"; ":any" ]

(* A lens whose steps leave no field is refused: registration must not accept
   a transformation that produces an empty record. Such a target cannot be
   written as a form (of_csexp refuses empty fields), so this is the
   document-free lens_total on a hand-built target. *)
let check_empty_result () =
  match Schema.of_csexp order_source with
  | Error error -> failf "the order source was refused with %s" (error_tag error)
  | Ok source ->
      let target =
        Schema.
          {
            name = "order";
            version = 2;
            lens = Some (1, [ Schema.Drop "a"; Schema.Drop "b" ]);
            fields = [];
          }
      in
      (match Schema.lens_total source target with
      | Error (Schema.Step_failed _) -> ()
      | Error error ->
          failf "an empty-result lens was refused with %s" (error_tag error)
      | Ok () -> failf "a lens that leaves no field was accepted");
      match
        Schema.apply_lens source target
          (record [ ("a", "kept"); ("b", "dropped") ])
      with
      | Error (Schema.Step_failed _) -> ()
      | Error error ->
          failf "applying an empty-result lens failed with %s" (error_tag error)
      | Ok _ -> failf "an empty-result lens was applied"

(* A document must match the source schema's field types and canonical key
   order before a lens may transform it. *)
let check_document_conformance () =
  let fields =
    [ field "a" ":int" []; field "b" ":bool" [];
      field "c" ":list" [ atom ":string" ] ]
  in
  let source = schema_form "order" "1" fields in
  let target = schema_form ~from:(from_form "1" []) "order" "2" fields in
  let list_form = form [ atom "x"; atom "y" ] in
  expect_lens_ok "a conforming document" source target
    (form
       [ form [ atom "a"; atom "1" ]; form [ atom "b"; atom "true" ];
         form [ atom "c"; list_form ] ])
    (form
       [ form [ atom "a"; atom "1" ]; form [ atom "b"; atom "true" ];
         form [ atom "c"; list_form ] ]);
  expect_lens_refused "a non-integer :int value" source target
    (form
       [ form [ atom "a"; atom "not-an-int" ]; form [ atom "b"; atom "true" ];
         form [ atom "c"; list_form ] ])
    "Bad_document";
  expect_lens_refused "an :int value outside int64" source target
    (form
       [ form [ atom "a"; atom "999999999999999999999999" ];
         form [ atom "b"; atom "true" ]; form [ atom "c"; list_form ] ])
    "Bad_document";
  expect_lens_refused "a non-boolean :bool value" source target
    (form
       [ form [ atom "a"; atom "1" ]; form [ atom "b"; atom "yes" ];
         form [ atom "c"; list_form ] ])
    "Bad_document";
  expect_lens_refused "a scalar in a :list field" source target
    (form
       [ form [ atom "a"; atom "1" ]; form [ atom "b"; atom "true" ];
         form [ atom "c"; atom "not-a-list" ] ])
    "Bad_document";
  expect_lens_refused "out-of-order document keys" source target
    (form [ form [ atom "b"; atom "true" ]; form [ atom "a"; atom "1" ];
            form [ atom "c"; form [ atom "x" ] ] ])
    "Bad_document"

(* wrap, split and program are refused rather than guessed. *)
let check_unsupported () =
  let target step =
    schema_form ~from:(from_form "1" [ step ]) "order" "2"
      [ field "a" ":string" []; field "b" ":string" [] ]
  in
  List.iter
    (fun (label, step) ->
      expect_parse_refused label "Unsupported_step" (target step))
    [ ("(wrap ...)", form [ atom "wrap"; atom "a"; atom "b" ]);
      ("(split ...)", form [ atom "split"; atom "a"; atom "b" ]);
      ("(program ...)", form [ atom "program"; atom "evaluator"; atom "sha256" ]) ]

let () =
  check_card_lens ();
  check_card_apply ();
  check_rename ();
  check_add ();
  check_drop ();
  check_order ();
  check_source_lens ();
  check_lens_total ();
  check_step_refusals ();
  check_empty_result ();
  check_document_conformance ();
  check_unsupported ();
  if !failures > 0 then begin
    Printf.printf "lens-conformance: %d failure(s)\n" !failures;
    exit 1
  end;
  Printf.printf "lens-conformance: ok\n"
