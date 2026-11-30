(* Independent conformance suite for Midden.Projection
   (spec.midden.borg.projections#projections/contract). Black-box: rows
   are changed only through apply and observed through get and fold. *)

open Midden

let failures = ref 0

let failf fmt =
  Printf.ksprintf
    (fun message ->
      incr failures;
      Printf.printf "projection-conformance: FAIL %s\n" message)
    fmt

let row values = values
let upsert key values = Projection.Upsert (key, row values)
let delete key = Projection.Delete key

let expect_ok label = function
  | Ok value -> value
  | Error error ->
      failf "%s was refused: %s" label
        (Projection.string_of_error error);
      Projection.empty

let expect_error label expected = function
  | Ok _ -> failf "%s was accepted" label
  | Error error ->
      let actual =
        match error with
        | Projection.Missing_row _ -> "Missing_row"
        | Projection.Type_mismatch _ -> "Type_mismatch"
      in
      if actual <> expected then
        failf "%s was refused with %s, expected %s" label actual expected

let expect_row label actual expected =
  match actual with
  | None -> failf "%s: row is missing" label
  | Some row ->
      if row <> expected then failf "%s: row did not match" label

let check_upsert_delete () =
  let table =
    expect_ok "the first upsert"
      (Projection.apply Projection.empty
         [ upsert "a" [ ("x", Projection.Text "one"); ("y", Projection.Int 1) ] ])
  in
  expect_row "the inserted row" (Projection.get table "a")
    [ ("x", Projection.Text "one"); ("y", Projection.Int 1) ];
  let table =
    expect_ok "the replacement upsert"
      (Projection.apply table [ upsert "a" [ ("x", Projection.Text "two") ] ])
  in
  (* Upsert replaces the whole row; it does not merge. *)
  expect_row "the replaced row" (Projection.get table "a")
    [ ("x", Projection.Text "two") ];
  let table = expect_ok "deleting an absent key" (Projection.apply table [ delete "missing" ]) in
  let table = expect_ok "deleting a present key" (Projection.apply table [ delete "a" ]) in
  if Projection.get table "a" <> None then failf "delete left a row behind";
  if Projection.fold table <> [] then failf "delete left a row in fold"

let check_order () =
  let table =
    expect_ok "ordered upserts"
      (Projection.apply Projection.empty
         [ upsert "b" [ ("z", Projection.Bool true); ("a", Projection.Null) ];
           upsert "a" [ ("k", Projection.Text "v") ];
           upsert "c" [ ("arr", Projection.Array [ Projection.Int 1 ]);
                        ("json", Projection.Json "{}") ] ])
  in
  let keys = List.map fst (Projection.fold table) in
  if keys <> [ "a"; "b"; "c" ] then
    failf "fold returned keys in the wrong order";
  (match Projection.get table "b" with
  | Some [ ("z", _); ("a", _) ] -> ()
  | Some _ -> failf "upsert did not preserve the stored pair order"
  | None -> failf "the b row is missing")

let check_arithmetic () =
  let table =
    expect_ok "the aggregate row"
      (Projection.apply Projection.empty
         [ upsert "lane" [ ("label", Projection.Text "todo");
                            ("count", Projection.Int 5) ] ])
  in
  let table =
    expect_ok "add and subtract"
      (Projection.apply table
         [ Projection.Add { key = "lane"; column = "count"; delta = 3 };
           Projection.Add { key = "lane"; column = "count"; delta = -1 };
           Projection.Subtract { key = "lane"; column = "count"; delta = 2 } ])
  in
  expect_row "the adjusted row" (Projection.get table "lane")
    [ ("label", Projection.Text "todo"); ("count", Projection.Int 5) ];
  expect_error "adding to an absent row" "Missing_row"
    (Projection.apply table
       [ Projection.Add { key = "missing"; column = "count"; delta = 1 } ]);
  expect_error "adding to a non-int column" "Type_mismatch"
    (Projection.apply table
       [ Projection.Add { key = "lane"; column = "label"; delta = 1 } ]);
  expect_error "subtracting from a missing column" "Type_mismatch"
    (Projection.apply table
       [ Projection.Subtract { key = "lane"; column = "missing"; delta = 1 } ])

(* A program's arithmetic is OCaml int arithmetic: overflow wraps rather than
   becoming an error. *)
let check_overflow_wraps () =
  let table =
    expect_ok "the overflow row"
      (Projection.apply Projection.empty
         [ upsert "k" [ ("n", Projection.Int max_int) ] ])
  in
  let table =
    expect_ok "adding past max_int"
      (Projection.apply table
         [ Projection.Add { key = "k"; column = "n"; delta = 1 } ])
  in
  expect_row "the wrapped cell" (Projection.get table "k")
    [ ("n", Projection.Int min_int) ];
  let table =
    expect_ok "subtracting below min_int"
      (Projection.apply table
         [ Projection.Subtract { key = "k"; column = "n"; delta = 1 } ])
  in
  expect_row "the subtracted wrap" (Projection.get table "k")
    [ ("n", Projection.Int max_int) ]

let check_duplicate_cell_uses_first () =
  let table =
    expect_ok "the duplicate cell row"
      (Projection.apply Projection.empty
         [ upsert "k"
             [ ("n", Projection.Int 1); ("n", Projection.Int 10) ] ])
  in
  let table =
    expect_ok "adjusting the duplicate cell"
      (Projection.apply table [ Projection.Add { key = "k"; column = "n"; delta = 1 } ])
  in
  expect_row "the duplicate cell" (Projection.get table "k")
    [ ("n", Projection.Int 2); ("n", Projection.Int 10) ]

(* The row exists but the named column holds something other than an int:
   that is Type_mismatch, not Missing_row. *)
let check_non_int_columns () =
  let table =
    expect_ok "the boolean row"
      (Projection.apply Projection.empty
         [ upsert "k" [ ("flag", Projection.Bool true) ] ])
  in
  expect_error "adding to a bool column" "Type_mismatch"
    (Projection.apply table
       [ Projection.Add { key = "k"; column = "flag"; delta = 1 } ])

(* Operations take effect left to right: a later upsert sees the earlier
   delete, and an adjust after a delete in the same sequence fails. *)
let check_operations_apply_in_order () =
  let table =
    expect_ok "the ordered row"
      (Projection.apply Projection.empty
         [ upsert "k" [ ("n", Projection.Int 1) ] ])
  in
  let table =
    expect_ok "delete then upsert"
      (Projection.apply table
         [ delete "k"; upsert "k" [ ("n", Projection.Int 2) ] ])
  in
  expect_row "the reinserted row" (Projection.get table "k")
    [ ("n", Projection.Int 2) ];
  expect_error "an adjust after the delete" "Missing_row"
    (Projection.apply table
       [ delete "k"; Projection.Add { key = "k"; column = "n"; delta = 1 } ])

let check_failure_sequence () =
  let table =
    expect_ok "the starting row"
      (Projection.apply Projection.empty
         [ upsert "k" [ ("n", Projection.Int 1) ] ])
  in
  let before = Projection.get table "k" in
  (match
     Projection.apply table
       [ upsert "k" [ ("n", Projection.Int 2) ];
         Projection.Add { key = "missing"; column = "n"; delta = 1 };
         upsert "later" [ ("n", Projection.Int 3) ] ]
   with
  | Ok _ -> failf "a failing operation sequence was accepted"
  | Error (Projection.Missing_row "missing") -> ()
  | Error error ->
      failf "the failing sequence returned %s" (Projection.string_of_error error));
  if Projection.get table "k" <> before then
    failf "a failed sequence changed the original table";
  if Projection.get table "later" <> None then
    failf "a failed sequence leaked a later upsert";
  let empty = expect_ok "an empty operation list" (Projection.apply table []) in
  if Projection.fold empty <> Projection.fold table then
    failf "an empty operation list changed the table"

let () =
  check_upsert_delete ();
  check_order ();
  check_arithmetic ();
  check_overflow_wraps ();
  check_duplicate_cell_uses_first ();
  check_non_int_columns ();
  check_operations_apply_in_order ();
  check_failure_sequence ();
  if !failures > 0 then begin
    Printf.printf "projection-conformance: %d failure(s)\n" !failures;
    exit 1
  end;
  Printf.printf "projection-conformance: ok\n"
