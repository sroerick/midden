(* Independent conformance suite for Midden.Log_commits
   (spec.midden.borg.log#log/commits-tests).

   Black-box: every case goes through the public [Log_commits.chain_hash] /
   [Log_commits.to_record] / [Log_commits.of_record] / [Log_commits.t] pair
   only, never an internal helper. The two pinned digests come from the
   canonical encoding (byte-sorted keys, empty atom for an absent optional,
   prev_chain prefix) derived outside this module, so the suite fails if the
   field order, the empty atom or the prefix drifts. *)

open Midden

let failures = ref 0

let failf fmt =
  Printf.ksprintf
    (fun message ->
      incr failures;
      Printf.printf "log-commits-conformance: FAIL %s\n" message)
    fmt

let hex64_nines = String.make 64 '9'
let at = "2026-01-01T00:00:00Z"

let published_none =
  "450764ab6ce533bae2a8e4c4fb881dd5ca431390b7da9d2dd"
  ^ "fab213cb923d3a7"

let published_prev =
  "99d6d4933c892231e5ecf4a9cd0096c2247f067b0d06636d91b1"
  ^ "07b45636dc66"

let hash ~prev_chain =
  Log_commits.chain_hash ~prev_chain ~entity:"card" ~prev:None
    ~head:(Some "h1") ~schema:(Some "s1") ~author:"u1" ~actor:None
    ~reason:None ~tx:"t1" ~at

let hash_of ~prev ~head ~prev_chain =
  Log_commits.chain_hash ~prev_chain ~entity:"card" ~prev ~head
    ~schema:(Some "s1") ~author:"u1" ~actor:None ~reason:None ~tx:"t1" ~at

let row ?(seq = 1) ?(prev = None) ?(head = Some "h1") ~prev_chain () =
  {
    Log_commits.seq;
    entity = "card";
    prev;
    head;
    schema = Some "s1";
    author = "u1";
    actor = None;
    reason = None;
    tx = "t1";
    at;
    chain = hash_of ~prev ~head ~prev_chain;
  }

(* A row record, as a field list, so a case can edit exactly one field. *)
let fields record =
  match Log_commits.to_record record with
  | Csexp.List elements -> elements
  | Csexp.Atom _ -> failwith "to_record did not build a record"

let rebuild elements = Csexp.List elements
let pair key value = Csexp.List [ Csexp.Atom key; value ]

let set_value key value elements =
  List.map
    (function
      | Csexp.List [ Csexp.Atom k; _ ] when String.equal k key -> pair key value
      | element -> element)
    elements

let drop_key key elements =
  List.filter
    (function
      | Csexp.List [ Csexp.Atom k; _ ] -> not (String.equal k key)
      | _ -> true)
    elements

let value_of key elements =
  let rec go = function
    | [] -> failwith (Printf.sprintf "no field %S" key)
    | Csexp.List [ Csexp.Atom k; value ] :: _ when String.equal k key -> value
    | _ :: rest -> go rest
  in
  go elements

(* chain_hash is sha256 rendered as 64 lowercase hex characters, and the
   same inputs hash the same twice. *)
let check_hash_shape () =
  let is_lower_hex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') in
  let check label digest =
    if String.length digest <> 64 then
      failf "%s: chain %S is not 64 characters" label digest
    else
      String.iter
        (fun c ->
          if not (is_lower_hex c) then
            failf "%s: chain %S is not lowercase hex" label digest)
        digest
  in
  check "no prev_chain" (hash ~prev_chain:None);
  check "prev_chain" (hash ~prev_chain:(Some hex64_nines));
  if not (String.equal (hash ~prev_chain:None) (hash ~prev_chain:None)) then
    failf "identical content fields hashed differently"

(* seq is storage allocation, not content: two rows that differ only in seq
   carry the same content record and the same chain. *)
let check_seq_not_hashed () =
  let left = fields (row ~seq:1 ~prev_chain:None ()) in
  let right = fields (row ~seq:2 ~prev_chain:None ()) in
  let chain_of record =
    match Log_commits.of_record ~prev_chain:None record with
    | Ok decoded -> Some decoded.Log_commits.chain
    | Error _ -> None
  in
  (match (chain_of (rebuild left), chain_of (rebuild right)) with
  | Some left_chain, Some right_chain ->
      if not (String.equal left_chain right_chain) then
        failf "seq changed the chain"
  | _ -> failf "a row differing only in seq was refused");
  let without_seq l = drop_key "seq" l in
  if without_seq left <> without_seq right then
    failf "rows differing only in seq carry different content records";
  if value_of "seq" left = value_of "seq" right then
    failf "seq was not written to the record"

(* The two published vectors pin the field order, the empty atom for an
   absent optional and the prev_chain prefix. *)
let check_published_vectors () =
  if not (String.equal (hash ~prev_chain:None) published_none) then
    failf "empty atom / field order vector: expected %S, found %S"
      published_none (hash ~prev_chain:None);
  if not (String.equal (hash ~prev_chain:(Some hex64_nines)) published_prev) then
    failf "prev_chain vector: expected %S, found %S" published_prev
      (hash ~prev_chain:(Some hex64_nines))

(* to_record then of_record round-trips a row, and an absent optional comes
   back as None. *)
let check_round_trip () =
  let original = row ~prev_chain:None () in
  match Log_commits.of_record ~prev_chain:None (Log_commits.to_record original) with
  | Error error ->
      failf "round-trip refused a valid row: %s"
        (Log_commits.string_of_error error)
  | Ok decoded ->
      if decoded <> original then failf "round-trip changed the row";
      if decoded.Log_commits.actor <> None then
        failf "an absent actor did not come back None";
      if decoded.Log_commits.reason <> None then
        failf "an absent reason did not come back None";
      if decoded.Log_commits.prev <> None then
        failf "an absent prev did not come back None";
      (* The same round-trip under a non-empty prev_chain. *)
      let chained = row ~prev_chain:(Some hex64_nines) () in
      match
        Log_commits.of_record ~prev_chain:(Some hex64_nines)
          (Log_commits.to_record chained)
      with
      | Error error ->
          failf "round-trip refused a chained row: %s"
            (Log_commits.string_of_error error)
      | Ok decoded -> if decoded <> chained then failf "chained round-trip changed the row"

(* A tombstone commit is a row with head = NULL that names the head it read:
   ordinary delete appends history, it does not erase the previous commit.
   head and prev are optional atoms, so both directions must survive. *)
let check_tombstone_round_trip () =
  let original = row ~prev:(Some "h0") ~head:None ~prev_chain:None () in
  match Log_commits.of_record ~prev_chain:None (Log_commits.to_record original) with
  | Error error ->
      failf "tombstone round-trip refused a valid row: %s"
        (Log_commits.string_of_error error)
  | Ok decoded ->
      if decoded <> original then failf "tombstone round-trip changed the row";
      if decoded.Log_commits.head <> None then
        failf "a tombstone head did not come back None";
      if decoded.Log_commits.prev <> Some "h0" then
        failf "a tombstone lost the head it named as prev"

let expect_bad_chain label record =
  match Log_commits.of_record ~prev_chain:None record with
  | Error (Log_commits.Bad_chain _) -> ()
  | Error error ->
      failf "%s: expected Bad_chain, found %s" label
        (Log_commits.string_of_error error)
  | Ok _ -> failf "%s: an edited chain was accepted" label

let expect_malformed label record =
  match Log_commits.of_record ~prev_chain:None record with
  | Error (Log_commits.Malformed _) -> ()
  | Error error ->
      failf "%s: expected Malformed, found %s" label
        (Log_commits.string_of_error error)
  | Ok _ -> failf "%s: a malformed row was accepted" label

(* A prev_chain that is neither absent nor 64 lowercase hex characters is
   Malformed, never Bad_chain: the prefix never reaches the hash. *)
let expect_malformed_prev_chain label prev_chain =
  match
    Log_commits.of_record ~prev_chain:(Some prev_chain)
      (Log_commits.to_record (row ~prev_chain:None ()))
  with
  | Error (Log_commits.Malformed _) -> ()
  | Error error ->
      failf "%s: expected Malformed, found %s" label
        (Log_commits.string_of_error error)
  | Ok _ -> failf "%s: a malformed prev_chain was accepted" label

let check_of_record_refusals () =
  let base = fields (row ~prev_chain:None ()) in
  let other_chain = String.make 64 'a' in
  expect_bad_chain "edited chain" (rebuild (set_value "chain" (Csexp.Atom other_chain) base));
  expect_malformed "missing field" (rebuild (drop_key "head" base));
  expect_malformed "extra field"
    (rebuild (base @ [ pair "zzz" (Csexp.Atom "1") ]));
  expect_malformed "reordered fields"
    (rebuild
       (match base with
       | first :: second :: rest -> second :: first :: rest
       | _ -> failwith "record too short to reorder"));
  expect_malformed "wrong-typed field"
    (rebuild (set_value "head" (Csexp.List [ Csexp.Atom "h1" ]) base));
  expect_malformed "seq 01" (rebuild (set_value "seq" (Csexp.Atom "01") base));
  expect_malformed "seq is not a number"
    (rebuild (set_value "seq" (Csexp.Atom "x") base));
  expect_malformed "empty required field"
    (rebuild (set_value "entity" (Csexp.Atom "") base));
  expect_malformed_prev_chain "prev_chain is not hex" "abc";
  expect_malformed_prev_chain "prev_chain is short" (String.make 63 '9');
  expect_malformed_prev_chain "prev_chain is uppercase" (String.make 64 'A');
  expect_malformed_prev_chain "prev_chain is not hex in place"
    (String.make 63 '9' ^ "z")

let () =
  check_hash_shape ();
  check_seq_not_hashed ();
  check_published_vectors ();
  check_round_trip ();
  check_tombstone_round_trip ();
  check_of_record_refusals ();
  if !failures > 0 then begin
    Printf.printf "log-commits-conformance: %d failure(s)\n" !failures;
    exit 1
  end;
  Printf.printf "log-commits-conformance: ok\n"
