(* Independent conformance suite for Midden.Log_refs
   (spec.midden.borg.log#log/refs-tests).

   Like the other midden conformance suites this is black-box: every case
   goes through the public [Log_refs.advance] / [find] / [fold] / [rebuild]
   surface only and asserts the error constructor, never message text. The
   equality that matters is [fold]: the derived index is the same value
   whether the heads arrived one at a time or were rebuilt from a shuffled
   list. *)

open Midden

let failures = ref 0

let failf fmt =
  Printf.ksprintf
    (fun message ->
      incr failures;
      Printf.printf "log-refs-conformance: FAIL %s\n" message)
    fmt

let show_option = function None -> "none" | Some s -> Printf.sprintf "%S" s

let show h =
  Printf.sprintf "{entity=%S; head=%s; schema=%s; seq=%d}" h.Log_refs.entity
    (show_option h.Log_refs.head)
    (show_option h.Log_refs.schema)
    h.Log_refs.seq

let show_all t = String.concat " " (List.map show (Log_refs.fold t))

let head ?schema ?(seq = 0) entity head = Log_refs.{ entity; head; schema; seq }

(* [advance] that must succeed; a refusal is a failure and leaves [t]. *)
let advanced label t h =
  match Log_refs.advance t h with
  | Ok t -> t
  | Error e ->
      failf "%s: unexpected error %s" label (Log_refs.string_of_error e);
      t

(* advance records a head and find returns it for that entity; an unknown
   entity is not there. *)
let check_advance_and_find () =
  if Log_refs.find Log_refs.empty "a" <> None then
    failf "empty index already found an entity";
  let h = head ~seq:1 ~schema:"sch1" "a" (Some "h1") in
  let t = advanced "advance of a fresh entity" Log_refs.empty h in
  (match Log_refs.find t "a" with
  | None -> failf "advance did not record the entity"
  | Some found ->
      if found <> h then
        failf "find returned %s, expected %s" (show found) (show h));
  if Log_refs.find t "b" <> None then
    failf "find invented an unknown entity"

(* An equal or lower seq is refused with Stale_seq naming entity, have and
   got, and leaves t untouched. *)
let check_stale_seq () =
  let t = advanced "seed" Log_refs.empty (head ~seq:5 "a" (Some "h5")) in
  List.iter
    (fun got ->
      (match Log_refs.advance t (head ~seq:got "a" (Some "other")) with
      | Ok _ -> failf "advance accepted seq %d over seq 5" got
      | Error (Log_refs.Stale_seq { entity; have; got = seen }) ->
          if entity <> "a" then failf "Stale_seq named entity %S" entity;
          if have <> 5 then failf "Stale_seq reported have %d, expected 5" have;
          if seen <> got then
            failf "Stale_seq reported got %d, expected %d" seen got);
      (* The refused advance must not have moved the head. *)
      match Log_refs.find t "a" with
      | Some found when found.Log_refs.head = Some "other" ->
          failf "refused advance of seq %d changed the index" got
      | _ -> ())
    [ 5; 4; 0 ]

(* fold returns heads in entity byte order. *)
let check_fold_order () =
  let t =
    List.fold_left
      (fun t (entity, seq) ->
        advanced "insert" t (head ~seq entity (Some entity)))
      Log_refs.empty
      [ ("c", 1); ("a", 2); ("b", 3) ]
  in
  let entities = List.map (fun h -> h.Log_refs.entity) (Log_refs.fold t) in
  if entities <> [ "a"; "b"; "c" ] then
    failf "fold returned entity order [%s]" (String.concat "; " entities)

(* rebuild from a shuffled list equals the incrementally advanced index:
   fold (rebuild hs) is the same list as fold t built by advance. *)
let check_rebuild_equals_advance () =
  let hs =
    [ head ~seq:4 "b" (Some "b4"); head ~seq:1 "c" None;
      head ~seq:3 "a" (Some "a3"); head ~seq:2 "b" (Some "b2") ]
  in
  let incremental =
    List.fold_left (fun t h -> advanced "incremental" t h) Log_refs.empty
      (List.sort (fun a b -> compare a.Log_refs.seq b.Log_refs.seq) hs)
  in
  let shuffled = [ List.nth hs 2; List.nth hs 0; List.nth hs 3; List.nth hs 1 ] in
  match Log_refs.rebuild shuffled with
  | Error e ->
      failf "rebuild of a valid list failed: %s" (Log_refs.string_of_error e)
  | Ok rebuilt ->
      if show_all rebuilt <> show_all incremental then
        failf "rebuild gave [%s], advance gave [%s]" (show_all rebuilt)
          (show_all incremental)

(* rebuild refuses a duplicate seq for one entity. *)
let check_rebuild_duplicate_seq () =
  match
    Log_refs.rebuild
      [ head ~seq:2 "a" (Some "first"); head ~seq:2 "a" (Some "second") ]
  with
  | Ok t -> failf "rebuild accepted a duplicate seq and gave [%s]" (show_all t)
  | Error (Log_refs.Stale_seq { entity; have; got }) ->
      if entity <> "a" then failf "duplicate seq named entity %S" entity;
      if have <> got then
        failf "duplicate seq reported have %d, got %d" have got

(* A tombstone (head = None) round-trips through advance, find, fold and
   rebuild. *)
let check_tombstone () =
  let t = advanced "tombstone" Log_refs.empty (head ~seq:1 "e" None) in
  (match Log_refs.find t "e" with
  | Some { Log_refs.head = None; _ } -> ()
  | Some found -> failf "tombstone read back as %s" (show found)
  | None -> failf "tombstone was not recorded");
  (match Log_refs.fold t with
  | [ { Log_refs.head = None; entity = "e"; _ } ] -> ()
  | _ -> failf "fold of a tombstone gave [%s]" (show_all t));
  match Log_refs.rebuild [ head ~seq:1 "e" None ] with
  | Error e ->
      failf "rebuild of a tombstone failed: %s" (Log_refs.string_of_error e)
  | Ok rebuilt ->
      if show_all rebuilt <> show_all t then
        failf "rebuild of a tombstone gave [%s], advance gave [%s]"
          (show_all rebuilt) (show_all t)

let () =
  check_advance_and_find ();
  check_stale_seq ();
  check_fold_order ();
  check_rebuild_equals_advance ();
  check_rebuild_duplicate_seq ();
  check_tombstone ();
  if !failures > 0 then begin
    Printf.printf "log-refs-conformance: %d failure(s)\n" !failures;
    exit 1
  end;
  Printf.printf "log-refs-conformance: ok\n"
