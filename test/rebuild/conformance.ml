(* Independent conformance suite for Midden.Rebuild
   (spec.midden.borg.projections#projections/rebuild-and-swap). *)

open Midden

let failures = ref 0

let failf fmt =
  Printf.ksprintf
    (fun message ->
      incr failures;
      Printf.printf "rebuild-conformance: FAIL %s\n" message)
    fmt

let expect_ok label = function
  | Ok value -> value
  | Error error ->
      failf "%s was refused: %s" label (Rebuild.string_of_error error);
      Rebuild.empty

let check_first_build () =
  let t = Rebuild.empty in
  if Rebuild.live t "cards" <> None then failf "empty had a live table";
  if Rebuild.previous t "cards" <> None then failf "empty had a previous table";
  let t = expect_ok "the first build" (Rebuild.begin_build t "cards" "new") in
  if Rebuild.live t "cards" <> None then
    failf "begin_build made a table live";
  (match Rebuild.begin_build t "cards" "again" with
  | Error (Rebuild.Busy "cards") -> ()
  | Error error ->
      failf "a concurrent build failed with %s" (Rebuild.string_of_error error)
  | Ok _ -> failf "a second build for one name was accepted");
  let t = expect_ok "the first swap" (Rebuild.swap t "cards") in
  if Rebuild.live t "cards" <> Some "new" then
    failf "swap did not make the build live";
  if Rebuild.previous t "cards" <> None then
    failf "a first build created a previous table"

let check_replacement () =
  let t = expect_ok "the initial swap" (Rebuild.swap (expect_ok "the initial build" (Rebuild.begin_build Rebuild.empty "cards" "old")) "cards") in
  let t = expect_ok "the replacement build" (Rebuild.begin_build t "cards" "new") in
  let t = expect_ok "the replacement swap" (Rebuild.swap t "cards") in
  if Rebuild.live t "cards" <> Some "new" then failf "the replacement is not live";
  if Rebuild.previous t "cards" <> Some "old" then
    failf "the replaced table is not previous";
  let t = Rebuild.drop_previous t "cards" in
  if Rebuild.previous t "cards" <> None then failf "drop_previous kept the table";
  if Rebuild.live t "cards" <> Some "new" then failf "drop_previous touched the live table";
  if Rebuild.drop_previous t "cards" <> t then failf "drop_previous with nothing to drop changed t";
  (* A second swap replaces previous rather than accumulating. *)
  let t = expect_ok "the second replacement build" (Rebuild.begin_build t "cards" "newer") in
  let t = expect_ok "the second replacement swap" (Rebuild.swap t "cards") in
  if Rebuild.previous t "cards" <> Some "new" then
    failf "the second swap did not replace previous"

let check_errors_and_independence () =
  match Rebuild.swap Rebuild.empty "cards" with
  | Error (Rebuild.No_build "cards") -> ()
  | Error error -> failf "a missing swap failed with %s" (Rebuild.string_of_error error)
  | Ok _ -> failf "a swap without a build was accepted";
  let t =
    expect_ok "two builds"
      (Rebuild.begin_build
         (expect_ok "cards build" (Rebuild.begin_build Rebuild.empty "cards" "card-table"))
         "lanes" "lane-table")
  in
  let t = expect_ok "cards swap" (Rebuild.swap t "cards") in
  if Rebuild.live t "lanes" <> None then
    failf "swapping cards changed an unbuilt lanes table";
  if Rebuild.live t "cards" <> Some "card-table" then
    failf "swapping cards did not leave it live"

let () =
  check_first_build ();
  check_replacement ();
  check_errors_and_independence ();
  if !failures > 0 then begin
    Printf.printf "rebuild-conformance: %d failure(s)\n" !failures;
    exit 1
  end;
  Printf.printf "rebuild-conformance: ok\n"
