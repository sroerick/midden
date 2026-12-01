(* Independent conformance suite for Midden.Declarative
   (spec.midden.borg.projections#projections/declarative). Black-box:
   forms are read, rendered and hashed through the public surface only. *)

open Midden

let failures = ref 0

let failf fmt =
  Printf.ksprintf
    (fun message ->
      incr failures;
      Printf.printf "declarative-conformance: FAIL %s\n" message)
    fmt

let atom value = Csexp.Atom value
let form values = Csexp.List values
let reads = form [ atom "reads"; atom "card"; atom "2" ]

let projection clauses =
  form (atom "projection" :: atom "open-cards" :: reads :: clauses)

let error_tag = function
  | Declarative.Malformed _ -> "Malformed"
  | Declarative.Not_retractable _ -> "Not_retractable"

let expect_refused label expected value =
  match Declarative.of_csexp value with
  | Ok parsed ->
      failf "%s was accepted as %s" label
        (Csexp.encode (Declarative.to_csexp parsed))
  | Error error ->
      let actual = error_tag error in
      if actual <> expected then
        failf "%s was refused with %s, expected %s" label actual expected

let parse label value =
  match Declarative.of_csexp value with
  | Ok parsed -> parsed
  | Error error ->
      failf "%s was refused: %s" label
        (Declarative.string_of_error error);
      exit 1

let full_form =
  projection
    [ form [ atom "group"; atom "lane" ];
      form [ atom "where"; form [ atom "not"; form [ atom "="; atom "lane"; atom "\"done\"" ] ] ];
      form
        [ atom "columns"; atom "name"; atom "lane"; atom "priority";
          form [ atom "owner"; atom "author" ] ];
      form [ atom "index"; form [ atom "lane"; atom "priority" ] ];
      form [ atom "aggregate"; form [ atom "count" ];
             form [ atom "sum"; atom "priority" ] ] ]

let check_full_form () =
  match Declarative.of_csexp full_form with
  | Error error ->
      failf "the full form was refused: %s"
        (Declarative.string_of_error error)
  | Ok parsed ->
      let open Declarative in
      if parsed.name <> "open-cards" then
        failf "the full form names %S" parsed.name;
      if parsed.schema <> "card" || parsed.version <> 2 then
        failf "the full form reads %s %d" parsed.schema parsed.version;
      if parsed.group <> [ "lane" ] then failf "the group was not preserved";
      if
        parsed.where
        <> Some
             (Not (Compare ("lane", Eq, Str "done")))
      then failf "the where predicate was not parsed";
      if
        parsed.columns
        <> [ Field "name"; Field "lane"; Field "priority";
             Renamed { output = "owner"; source = "author" } ]
      then failf "the columns were not parsed";
      if parsed.index <> [ [ "lane"; "priority" ] ] then
        failf "the index was not parsed";
      if parsed.aggregates <> [ Count; Sum "priority" ] then
        failf "the aggregates were not parsed";
      let rendered = to_csexp parsed in
      if rendered <> full_form then
        failf "the full form did not render canonically"
      else
        match of_csexp rendered with
        | Ok again when again = parsed -> ()
        | Ok _ -> failf "the rendered form did not parse back to the same value"
        | Error error ->
            failf "the rendered form was refused: %s" (string_of_error error)

(* Version 0 is legal, and an absent clause is omitted rather than written
   empty: a reads-only form is exactly what it renders back. *)
let check_minimal_and_version_zero () =
  let minimal =
    form
      [ atom "projection"; atom "p";
        form [ atom "reads"; atom "card"; atom "0" ] ]
  in
  match Declarative.of_csexp minimal with
  | Error error ->
      failf "a version-0 reads-only form was refused: %s"
        (Declarative.string_of_error error)
  | Ok parsed ->
      if parsed.Declarative.version <> 0 then
        failf "a version-0 form parsed version %d" parsed.Declarative.version;
      let rendered = Declarative.to_csexp parsed in
      if rendered <> minimal then
        failf "a reads-only form rendered %s, expected %s"
          (Csexp.encode rendered) (Csexp.encode minimal)

let check_literals_and_predicates () =
  let lit spelling =
    match Declarative.of_csexp (projection [ form [ atom "where"; form [ atom "="; atom "a"; atom spelling ] ] ]) with
    | Ok { Declarative.where = Some (Compare ("a", Declarative.Eq, literal)); _ } -> Some literal
    | Ok _ -> failf "the literal %S did not parse" spelling; None
    | Error error -> failf "the literal %S was refused: %s" spelling (Declarative.string_of_error error); None
  in
  if lit "\"quoted\"" <> Some (Declarative.Str "quoted") then
    failf "a quoted string did not parse as Str";
  (* A Str therefore never spells a reserved atom: the surrounding quotes are
     the only thing that makes a literal, so a quoted "true" is the string. *)
  if lit "\"true\"" <> Some (Declarative.Str "true") then
    failf "a quoted true did not parse as Str";
  if lit "\"1\"" <> Some (Declarative.Str "1") then
    failf "a quoted integer did not parse as Str";
  if lit "true" <> Some (Declarative.Bool true) then failf "true did not parse as Bool true";
  if lit "false" <> Some (Declarative.Bool false) then failf "false did not parse as Bool false";
  if lit "null" <> Some Declarative.Null then failf "null did not parse as Null";
  if lit "-7" <> Some (Declarative.Int (-7)) then failf "-7 did not parse as Int";
  List.iter
    (fun spelling ->
      expect_refused ("the literal " ^ spelling) "Malformed"
        (projection [ form [ atom "where"; form [ atom "="; atom "a"; atom spelling ] ] ]))
      [ "bare"; "01"; "-0"; "+1"; "1.0"; "999999999999999999999999" ];
  let open Declarative in
  let check_predicate label spelling expected =
    match of_csexp (projection [ form [ atom "where"; form [ atom "not"; form [ atom spelling ] ] ] ]) with
    | Ok { where = Some (Not predicate); _ } when predicate = expected -> ()
    | Ok _ -> failf "%s did not render the expected empty predicate" label
    | Error error ->
        failf "%s was refused: %s" label (string_of_error error)
  in
  check_predicate "empty and" "and" (And []);
  check_predicate "empty or" "or" (Or [])

let check_refusals () =
  let with_clauses clauses =
    form (atom "projection" :: atom "open-cards" :: reads :: clauses)
  in
  expect_refused "an empty projection" "Malformed" (form [ atom "projection" ]);
  expect_refused "an empty name" "Malformed"
    (form [ atom "projection"; atom ""; reads ]);
  List.iter
    (fun clauses ->
      expect_refused "the malformed clause set" "Malformed"
        (form (atom "projection" :: atom "p" :: reads :: clauses)))
    [ [ form [ atom "reads"; atom "card"; atom "2" ] ];
      [ form [ atom "bogus"; atom "x" ] ];
      [ form [ atom "group" ] ];
      [ form [ atom "group"; atom "a"; atom "a" ] ];
      [ form [ atom "columns" ] ];
      [ form [ atom "columns"; atom "a"; atom "a" ] ];
      [ form [ atom "index" ] ];
      [ form [ atom "index"; form [] ] ];
      [ form [ atom "aggregate" ] ];
      [ form [ atom "index"; form [ atom "a" ] ];
        form [ atom "group"; atom "a" ] ];
      [ form [ atom "columns"; atom "a";
               form [ atom "a"; atom "source" ] ] ];
      [ form [ atom "group"; atom "" ] ];
      [ form [ atom "columns"; form [ atom ""; atom "source" ] ] ];
      [ form [ atom "columns"; form [ atom "output"; atom "" ] ] ];
      (* projections read one schema: there is no join clause to write *)
      [ form [ atom "join"; atom "cards"; atom "lane" ] ] ];
  List.iter
    (fun version ->
      expect_refused ("the version " ^ version) "Malformed"
        (form [ atom "projection"; atom "p";
                form [ atom "reads"; atom "card"; atom version ] ]))
    [ ""; "01"; "-1"; "x"; "999999999999999999999999" ];
  List.iter
    (fun steps ->
      expect_refused "the malformed predicate" "Malformed"
        (with_clauses [ form (atom "where" :: steps) ]))
    [ [ form [ atom "="; atom "a"; form [] ] ];
      [ form [ atom "="; atom ""; atom "x" ] ];
      [ form [ atom "%%"; atom "a"; atom "x" ] ];
      [ form [ atom "not" ] ] ]

let check_aggregates () =
  List.iter
    (fun aggregate ->
      expect_refused "the non-retractable aggregate" "Not_retractable"
        (projection [ form [ atom "aggregate"; aggregate ] ]))
    [ form [ atom "min"; atom "a" ]; form [ atom "max"; atom "a" ];
      form [ atom "distinct"; atom "a" ] ];
  List.iter
    (fun aggregate ->
      expect_refused "the malformed aggregate" "Malformed"
        (projection [ form [ atom "aggregate"; aggregate ] ]))
    [ form [ atom "bogus" ]; form [ atom "count"; atom "a" ];
      form [ atom "sum" ]; form [ atom "sum"; atom "" ] ]

let check_hash () =
  let parsed = parse "the hash form" full_form in
  let first = Declarative.form_hash parsed in
  let second = Declarative.form_hash (parse "the hash form again" full_form) in
  if first <> second then failf "identical forms hashed differently";
  let reordered =
    parse "the reordered form"
      (projection [ form [ atom "columns"; atom "lane"; atom "name" ];
                    form [ atom "aggregate"; form [ atom "count" ] ] ])
  in
  if Declarative.form_hash reordered = first then
    failf "different forms hashed the same"

(* [to_csexp] writes a clause only when it carries something: a form with a
   group and a where and nothing else renders back byte-identical, without
   empty columns, index or aggregate clauses appended. *)
let check_omitted_clauses () =
  let sparse =
    projection
      [ form [ atom "group"; atom "lane"; atom "priority" ];
        form [ atom "where"; form [ atom "="; atom "lane"; atom "\"quoted\"" ] ] ]
  in
  let parsed = parse "the sparse form" sparse in
  let rendered = Declarative.to_csexp parsed in
  if rendered <> sparse then
    failf "a sparse form rendered %s, expected %s" (Csexp.encode rendered)
      (Csexp.encode sparse);
  (* A Str literal is always spelled with its surrounding quotes, so the
     literal round-trips through the canonical rendering. *)
  match parsed.Declarative.where with
  | Some (Declarative.Compare ("lane", Declarative.Eq, Declarative.Str "quoted")) ->
      ()
  | _ -> failf "the quoted literal did not survive the canonical rendering"

(* Order inside a clause is part of the declaration: a reordered group names
   the same fields but is a different form, so the hashes differ. *)
let check_group_order_moves_hash () =
  let hash fields =
    Declarative.form_hash
      (parse "the group order form"
         (projection [ form (atom "group" :: fields) ]))
  in
  if
    hash [ atom "lane"; atom "priority" ]
    = hash [ atom "priority"; atom "lane" ]
  then failf "a reordered group hashed the same"

(* Every comparison spelling is a written shape of its own: each parses to its
   [cmp] and renders back byte-identical, so the predicate spelling is what
   [form_hash] sees and no two spellings collapse onto one form. *)
let check_comparison_spellings () =
  let open Declarative in
  List.iter
    (fun (spelling, expected) ->
      let written =
        projection
          [ form
              [ atom "where";
                form [ atom spelling; atom "priority"; atom "3" ] ] ]
      in
      match Declarative.of_csexp written with
      | Error error ->
          failf "the comparison %S was refused: %s" spelling
            (Declarative.string_of_error error)
      | Ok parsed ->
          if parsed.where <> Some (Compare ("priority", expected, Int 3)) then
            failf "the comparison %S did not parse" spelling;
          let rendered = Declarative.to_csexp parsed in
          if rendered <> written then
            failf "the comparison %S did not render canonically" spelling)
    [ ("=", Eq); ("!=", Ne); ("<", Lt); ("<=", Le); (">", Gt); (">=", Ge) ]

let () =
  check_full_form ();
  check_comparison_spellings ();
  check_minimal_and_version_zero ();
  check_literals_and_predicates ();
  check_refusals ();
  check_aggregates ();
  check_hash ();
  check_omitted_clauses ();
  check_group_order_moves_hash ();
  if !failures > 0 then begin
    Printf.printf "declarative-conformance: %d failure(s)\n" !failures;
    exit 1
  end;
  Printf.printf "declarative-conformance: ok\n"
