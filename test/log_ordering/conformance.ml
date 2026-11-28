(* Independent conformance suite for Midden.Log_ordering
   (spec.midden.borg.log#log/ordering-tests).

   Black-box: every case goes through [Log_ordering.empty] / [append] /
   [commits] / [next_seq] only, and asserts the [Conflict] constructor. The
   suite pins the two orderings the module promises: a per-entity chain that
   refuses a stale [prev] without touching [t], and a global sequence that a
   refused write does not consume. *)

open Midden

let failures = ref 0

let failf fmt =
  Printf.ksprintf
    (fun message ->
      incr failures;
      Printf.printf "log-ordering-conformance: FAIL %s\n" message)
    fmt

let string_of_head = function
  | None -> "none"
  | Some head -> Printf.sprintf "%S" head

let mk ~entity ~prev ~head ~chain =
  {
    Log_ordering.entity;
    prev;
    head;
    schema = None;
    author = "alice";
    actor = None;
    reason = None;
    tx = "tx-1";
    at = "2026-11-22T00:00:00Z";
    chain;
  }

let append t ~entity ~prev ~head ~chain =
  Log_ordering.append t (mk ~entity ~prev ~head ~chain)

let expect_ok label = function
  | Ok (seq, t) -> (seq, t)
  | Error e ->
      failf "%s: refused with %s" label (Log_ordering.string_of_error e);
      (0, Log_ordering.empty)

let expect_conflict label expected = function
  | Ok (seq, _) -> failf "%s: accepted at seq %d" label seq
  | Error (Log_ordering.Conflict head) ->
      if head <> expected then
        failf "%s: Conflict carries %s, expected %s" label (string_of_head head)
          (string_of_head expected)

let expect_seq label t expected =
  let got = Log_ordering.next_seq t in
  if got <> expected then failf "%s: next_seq %d, expected %d" label got expected

let check_create () =
  let t = Log_ordering.empty in
  expect_seq "empty" t 1;
  let seq, t =
    expect_ok "create"
      (append t ~entity:"doc/a" ~prev:None ~head:(Some "c1") ~chain:"chain-1")
  in
  if seq <> 1 then failf "create: seq %d, expected 1" seq;
  expect_seq "create" t 2;
  match Log_ordering.commits t with
  | [ (s, w) ] ->
      if s <> 1 then failf "create: commit seq %d, expected 1" s;
      if w.Log_ordering.entity <> "doc/a" then
        failf "create: commit entity %S, expected %S" w.Log_ordering.entity
          "doc/a";
      if w.Log_ordering.head <> Some "c1" then
        failf "create: commit head %s, expected %S"
          (string_of_head w.Log_ordering.head)
          "c1"
  | commits -> failf "create: %d commits, expected 1" (List.length commits)

(* The store groups commits by tx and keeps the attribution fields, so append
   must carry the whole write through unchanged. *)
let check_write_fields_carried () =
  let write =
    {
      Log_ordering.entity = "doc/a";
      prev = None;
      head = Some "c1";
      schema = Some "sch1";
      author = "alice";
      actor = Some "agent-7";
      reason = Some "card-42";
      tx = "tx-42";
      at = "2026-11-22T00:00:00Z";
      chain = "chain-1";
    }
  in
  match Log_ordering.append Log_ordering.empty write with
  | Error e ->
      failf "write fields: refused with %s" (Log_ordering.string_of_error e)
  | Ok (_, t) -> (
      match Log_ordering.commits t with
      | [ (1, recorded) ] ->
          if recorded <> write then
            failf "write fields: append changed the write"
      | commits ->
          failf "write fields: %d commits, expected 1" (List.length commits))

(* Ordinary delete: a commit whose head is NULL names the head it read, stays
   in the log, and leaves the entity's current head None. History stays. *)
let check_tombstone_keeps_history () =
  let _, t =
    expect_ok "create"
      (append Log_ordering.empty ~entity:"doc/a" ~prev:None ~head:(Some "c1")
         ~chain:"chain-1")
  in
  let seq, t =
    expect_ok "tombstone"
      (append t ~entity:"doc/a" ~prev:(Some "c1") ~head:None ~chain:"chain-2")
  in
  if seq <> 2 then failf "tombstone: seq %d, expected 2" seq;
  expect_seq "tombstone" t 3;
  (match Log_ordering.commits t with
  | [ (1, create); (2, delete) ] ->
      if create.Log_ordering.head <> Some "c1" then
        failf "tombstone: the create commit was lost";
      if delete.Log_ordering.prev <> Some "c1" then
        failf "tombstone: prev %s, expected Some \"c1\""
          (string_of_head delete.Log_ordering.prev);
      if delete.Log_ordering.head <> None then
        failf "tombstone: head %s, expected none"
          (string_of_head delete.Log_ordering.head)
  | commits -> failf "tombstone: %d commits, expected 2" (List.length commits));
  (* A tombstoned entity's current head is None, so a recreate is accepted. *)
  let seq, _ =
    expect_ok "recreate after tombstone"
      (append t ~entity:"doc/a" ~prev:None ~head:(Some "c2") ~chain:"chain-3")
  in
  if seq <> 3 then failf "recreate after tombstone: seq %d, expected 3" seq

let check_write_naming_head () =
  let _, t =
    expect_ok "create"
      (append Log_ordering.empty ~entity:"doc/a" ~prev:None
         ~head:(Some "c1") ~chain:"chain-1")
  in
  let seq, t =
    expect_ok "write naming head"
      (append t ~entity:"doc/a" ~prev:(Some "c1") ~head:(Some "c2")
         ~chain:"chain-2")
  in
  if seq <> 2 then failf "write naming head: seq %d, expected 2" seq;
  expect_seq "write naming head" t 3;
  match Log_ordering.commits t with
  | [ (1, _); (2, w) ] ->
      if w.Log_ordering.prev <> Some "c1" then
        failf "write naming head: recorded prev %s, expected %S"
          (string_of_head w.Log_ordering.prev)
          "c1";
      if w.Log_ordering.head <> Some "c2" then
        failf "write naming head: recorded head %s, expected %S"
          (string_of_head w.Log_ordering.head)
          "c2"
  | commits -> failf "write naming head: %d commits, expected 2" (List.length commits)

let check_unknown_entity_conflicts_with_none () =
  expect_conflict "unknown entity" None
    (append Log_ordering.empty ~entity:"doc/missing" ~prev:(Some "c1")
       ~head:(Some "c2") ~chain:"chain-2")

let check_stale_head () =
  let _, t =
    expect_ok "create"
      (append Log_ordering.empty ~entity:"doc/a" ~prev:None
         ~head:(Some "c1") ~chain:"chain-1")
  in
  let _, t =
    expect_ok "second write"
      (append t ~entity:"doc/a" ~prev:(Some "c1") ~head:(Some "c2")
         ~chain:"chain-2")
  in
  let before = Log_ordering.commits t in
  expect_conflict "stale prev" (Some "c2")
    (append t ~entity:"doc/a" ~prev:(Some "c1") ~head:(Some "c3")
       ~chain:"chain-3");
  (* t is unchanged: same commits, same head, same next seq. *)
  if List.map fst (Log_ordering.commits t) <> List.map fst before then
    failf "stale prev: commits changed";
  expect_seq "stale prev" t 3;
  (match Log_ordering.commits t with
  | [ (1, _); (2, w) ] ->
      if w.Log_ordering.head <> Some "c2" then
        failf "stale prev: head moved to %s, expected %S"
          (string_of_head w.Log_ordering.head)
          "c2"
  | commits -> failf "stale prev: %d commits, expected 2" (List.length commits));
  (* A refused write does not consume a seq. *)
  let seq, _ =
    expect_ok "after refusal"
      (append t ~entity:"doc/a" ~prev:(Some "c2") ~head:(Some "c3")
         ~chain:"chain-3")
  in
  if seq <> 3 then failf "after refusal: seq %d, expected 3" seq

let check_independent_entities () =
  let _, t =
    expect_ok "create a"
      (append Log_ordering.empty ~entity:"doc/a" ~prev:None
         ~head:(Some "c1") ~chain:"chain-a1")
  in
  let _, t =
    expect_ok "create b"
      (append t ~entity:"doc/b" ~prev:None ~head:(Some "d1")
         ~chain:"chain-b1")
  in
  let seq, t =
    expect_ok "advance a"
      (append t ~entity:"doc/a" ~prev:(Some "c1") ~head:(Some "c2")
         ~chain:"chain-a2")
  in
  if seq <> 3 then failf "advance a: seq %d, expected 3" seq;
  (* b's head is still d1, so a stale prev for b is refused even while a
     moved on. *)
  expect_conflict "stale prev on b" (Some "d1")
    (append t ~entity:"doc/b" ~prev:None ~head:(Some "d2")
       ~chain:"chain-b2");
  let seq, t =
    expect_ok "advance b"
      (append t ~entity:"doc/b" ~prev:(Some "d1") ~head:(Some "d2")
         ~chain:"chain-b2")
  in
  if seq <> 4 then failf "advance b: seq %d, expected 4" seq;
  expect_seq "two entities" t 5;
  let seqs = List.map fst (Log_ordering.commits t) in
  if seqs <> [ 1; 2; 3; 4 ] then
    failf "two entities: commits ascending by seq, got [%s]"
      (String.concat "; " (List.map string_of_int seqs))

let check_chain_carried () =
  let chains = [ ""; "not-a-digest"; String.make 300 'z' ] in
  let t, _ =
    List.fold_left
      (fun (t, i) chain ->
        let seq = i in
        (* The first write creates the entity (prev = None); each later one
           names the head the previous write left, so the chain is the only
           thing that varies. *)
        let prev = if i = 1 then None else Some "c1" in
        match
          Log_ordering.append t
            (mk ~entity:"doc/a" ~prev ~head:(Some "c1") ~chain)
        with
        | Ok (count, t) ->
            if count <> seq then
              failf "chain carried: seq %d, expected %d" count seq;
            (t, i + 1)
        | Error e ->
            failf "chain carried: refused with %s"
              (Log_ordering.string_of_error e);
            (t, i + 1))
      (Log_ordering.empty, 1) chains
  in
  let published =
    List.filter_map (fun (_, w) -> Some w.Log_ordering.chain)
      (Log_ordering.commits t)
  in
  if published <> chains then
    failf "chain carried: commits carry [%s], expected [%s]"
      (String.concat "; " (List.map (Printf.sprintf "%S") published))
      (String.concat "; " (List.map (Printf.sprintf "%S") chains))

let () =
  check_create ();
  check_write_naming_head ();
  check_unknown_entity_conflicts_with_none ();
  check_stale_head ();
  check_independent_entities ();
  check_chain_carried ();
  check_write_fields_carried ();
  check_tombstone_keeps_history ();
  if !failures > 0 then begin
    Printf.printf "log-ordering-conformance: %d failure(s)\n" !failures;
    exit 1
  end;
  Printf.printf "log-ordering-conformance: ok\n"
