(* Independent conformance suite for Midden.Log_deletion
   (spec.midden.borg.log#log/deletion).

   Black-box: every case goes through the public Midden.Log_deletion,
   Midden.Log_commits and Midden.Log_refs interfaces only and asserts error
   constructors, never message text. *)

open Midden

let failures = ref 0

let failf fmt =
  Printf.ksprintf
    (fun message ->
      incr failures;
      Printf.printf "log-deletion-conformance: FAIL %s\n" message)
    fmt

let check label condition = if not condition then failf "%s" label

let spec ~seq ?prev ?schema ?actor ?reason entity author =
  Log_deletion.
    {
      seq;
      entity;
      prev;
      schema;
      author;
      actor;
      reason;
      tx = Printf.sprintf "tx%d" seq;
      at = Printf.sprintf "2026-12-02T00:00:%02dZ" (abs seq mod 60);
    }

let total = List.length

let chains t =
  List.map (fun (c : Log_commits.t) -> c.Log_commits.chain) (Log_deletion.commits t)

let seqs t = List.map (fun (c : Log_commits.t) -> c.Log_commits.seq) (Log_deletion.commits t)

let take n xs = List.filteri (fun i _ -> i < n) xs

let contains ~needle haystack =
  let n = String.length needle and h = String.length haystack in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let hex_of_string s =
  let out = Buffer.create (2 * String.length s) in
  String.iter (fun c -> Buffer.add_string out (Printf.sprintf "%02x" (Char.code c))) s;
  Buffer.contents out

let flip_first_hex s =
  if String.length s = 0 then "00"
  else
    let flipped = if s.[0] = '0' then '1' else '0' in
    String.init (String.length s) (fun i -> if i = 0 then flipped else s.[i])

let took label result =
  match result with
  | Ok value -> value
  | Error e ->
      failf "%s: unexpected error %s" label (Log_deletion.string_of_error e);
      Log_deletion.empty

let seed author =
  took "mint" (Log_deletion.mint ~secret:"seed-key" Log_deletion.empty author)

(* Verify that the global commit log replays cleanly under Log_commits:
   each row's chain hash must equal Log_commits.chain_hash over the
   immediately preceding commit's chain regardless of entity, and every row
   must round-trip through Log_commits.to_record / of_record. *)
let verify_global_commit_chain label commits =
  let rec go prev_chain = function
    | [] -> ()
    | (c : Log_commits.t) :: rest ->
        let expected =
          Log_commits.chain_hash ~prev_chain ~entity:c.entity ~prev:c.prev
            ~head:c.head ~schema:c.schema ~author:c.author ~actor:c.actor
            ~reason:c.reason ~tx:c.tx ~at:c.at
        in
        check
          (Printf.sprintf "%s: seq %d chain_hash matches global prev_chain" label c.seq)
          (String.equal c.chain expected);
        let record = Log_commits.to_record c in
        (match Log_commits.of_record ~prev_chain record with
        | Ok decoded ->
            check
              (Printf.sprintf "%s: seq %d round-trips via Log_commits.of_record" label c.seq)
              (decoded = c)
        | Error e ->
            failf "%s: seq %d failed Log_commits.of_record: %s" label c.seq
              (Log_commits.string_of_error e));
        go (Some c.chain) rest
  in
  go None commits

(* Ordinary deletes append tombstones, keep earlier rows/chains/seqs, keep
   shared values, enforce global seq monotonicity (including seq <= 0 and
   cross-entity seq), and replay cleanly through Log_commits and Log_refs. *)
let check_tombstone_and_global_chain () =
  let t = took "mint ada" (Log_deletion.mint ~secret:"k1" Log_deletion.empty "ada") in
  let t = took "mint bob" (Log_deletion.mint ~secret:"k2" t "bob") in
  let value_hash, t = Log_deletion.put_value t "shared-doc-bytes" in
  check "put_value did not return a 64-hex hash" (String.length value_hash = 64);
  check "put_value is not idempotent by hash"
    (let again, t = Log_deletion.put_value t "shared-doc-bytes" in
     String.equal again value_hash && total (Log_deletion.values t) = 1);

  (* Reject seq <= 0 on an empty commit log. *)
  (match Log_deletion.tombstone t (spec ~seq:0 "e1" "ada") with
  | Ok _ -> failf "seq=0 was accepted"
  | Error (Log_deletion.Stale_seq { entity; have; got }) ->
      check "seq=0 Stale_seq entity" (entity = "e1");
      check "seq=0 Stale_seq have" (have = 0);
      check "seq=0 Stale_seq got" (got = 0)
  | Error e -> failf "seq=0 expected Stale_seq, got %s" (Log_deletion.string_of_error e));
  (match Log_deletion.tombstone t (spec ~seq:(-5) "e1" "ada") with
  | Ok _ -> failf "seq=-5 was accepted"
  | Error (Log_deletion.Stale_seq { entity; have; got }) ->
      check "seq=-5 Stale_seq entity" (entity = "e1");
      check "seq=-5 Stale_seq have" (have = 0);
      check "seq=-5 Stale_seq got" (got = -5)
  | Error e -> failf "seq=-5 expected Stale_seq, got %s" (Log_deletion.string_of_error e));

  (* Interleaved multi-entity commits: e1@1, e2@2, e1@3. *)
  let t = took "commit e1@1" (Log_deletion.tombstone t (spec ~seq:1 "e1" "ada")) in
  let t = took "commit e2@2" (Log_deletion.tombstone t (spec ~seq:2 ~reason:"delete e2" "e2" "bob")) in
  let before_chains = chains t in
  let before_seqs = seqs t in
  let t = took "commit e1@3" (Log_deletion.tombstone t (spec ~seq:3 ~reason:"delete e1" "e1" "ada")) in
  let commits = Log_deletion.commits t in
  check "delete did not append exactly one row" (total commits = 3);
  check "delete dropped or reordered earlier chain hashes" (take 2 (chains t) = before_chains);
  check "delete dropped earlier seqs" (take 2 (seqs t) = before_seqs);
  (match List.nth_opt commits 2 with
  | Some last ->
      check "tombstone carries head = None" (last.Log_commits.head = None);
      check "tombstone recorded reason" (last.Log_commits.reason = Some "delete e1")
  | None -> failf "the tombstone row is missing");
  check "delete preserved shared value"
    (Log_deletion.get_value t value_hash = Some "shared-doc-bytes");

  (* Multi-entity global chain verification via Log_commits. *)
  verify_global_commit_chain "tombstone" commits;

  (* Global seq monotonicity: stale seq on same entity AND on a brand-new entity. *)
  (match Log_deletion.tombstone t (spec ~seq:3 "e1" "ada") with
  | Ok _ -> failf "equal seq on same entity was accepted"
  | Error (Log_deletion.Stale_seq { entity; have; got }) ->
      check "same-entity equal Stale_seq entity" (entity = "e1");
      check "same-entity equal Stale_seq have" (have = 3);
      check "same-entity equal Stale_seq got" (got = 3)
  | Error e -> failf "expected Stale_seq, got %s" (Log_deletion.string_of_error e));
  (match Log_deletion.tombstone t (spec ~seq:2 "e3" "ada") with
  | Ok _ -> failf "lower seq on new entity was accepted"
  | Error (Log_deletion.Stale_seq { entity; have; got }) ->
      check "cross-entity lower Stale_seq entity" (entity = "e3");
      check "cross-entity lower Stale_seq have" (have = 3);
      check "cross-entity lower Stale_seq got" (got = 2)
  | Error e -> failf "expected cross-entity Stale_seq, got %s" (Log_deletion.string_of_error e));
  (match Log_deletion.tombstone t (spec ~seq:3 "e3" "ada") with
  | Ok _ -> failf "equal seq on new entity was accepted"
  | Error (Log_deletion.Stale_seq { entity; have; got }) ->
      check "cross-entity equal Stale_seq entity" (entity = "e3");
      check "cross-entity equal Stale_seq have" (have = 3);
      check "cross-entity equal Stale_seq got" (got = 3)
  | Error e -> failf "expected cross-entity Stale_seq, got %s" (Log_deletion.string_of_error e));

  (* Malformed commit spec with empty entity. *)
  (match Log_deletion.tombstone t (spec ~seq:4 "" "ada") with
  | Ok _ -> failf "empty entity tombstone was accepted"
  | Error (Log_deletion.Malformed _) -> ()
  | Error e -> failf "expected Malformed for empty entity, got %s" (Log_deletion.string_of_error e))

(* Duplicate mint and sorted authors. *)
let check_mint_and_authors () =
  let t = Log_deletion.empty in
  let t = took "mint zoe" (Log_deletion.mint ~secret:"kz" t "zoe") in
  let t = took "mint ada" (Log_deletion.mint ~secret:"ka" t "ada") in
  let t = took "mint mia" (Log_deletion.mint ~secret:"km" t "mia") in
  check "authors are sorted" (Log_deletion.authors t = [ "ada"; "mia"; "zoe" ]);
  (match Log_deletion.mint ~secret:"ka2" t "ada" with
  | Ok _ -> failf "duplicate mint was accepted"
  | Error (Log_deletion.Malformed _) -> ()
  | Error e -> failf "duplicate mint expected Malformed, got %s" (Log_deletion.string_of_error e));
  (match Log_deletion.mint ~secret:"k0" t "" with
  | Ok _ -> failf "empty author mint was accepted"
  | Error (Log_deletion.Malformed _) -> ()
  | Error e -> failf "empty author mint expected Malformed, got %s" (Log_deletion.string_of_error e))

(* Sealing, opening, plaintext secrecy, and open_envelope authentication:
   malformed envelopes, corrupted ciphertext/tag, relocated (entity, field),
   tampered key_id (even with identical secret), and unknown key_id/author. *)
let check_seal_and_open_envelope () =
  let t = took "mint ada" (Log_deletion.mint ~secret:"shared-secret" Log_deletion.empty "ada") in
  let secret_text = "ada@example.org" in
  match Log_deletion.seal t ~author:"ada" ~entity:"e1" ~field:"email" secret_text with
  | Error e -> failf "seal refused: %s" (Log_deletion.string_of_error e)
  | Ok (hash, t) -> (
      check "sealed payload is a 64-hex value" (String.length hash = 64);
      check "values table holds sealed payload" (List.mem hash (Log_deletion.values t));
      (match Log_deletion.open_ t ~entity:"e1" ~field:"email" with
      | Error e -> failf "open_ refused: %s" (Log_deletion.string_of_error e)
      | Ok plaintext -> check "open_ returned plaintext" (plaintext = secret_text));
      (match Log_deletion.open_ t ~entity:"e1" ~field:"phone" with
      | Ok _ -> failf "open_ invented an unsealed field"
      | Error (Log_deletion.No_such_field { entity; field }) ->
          check "No_such_field entity" (entity = "e1");
          check "No_such_field field" (field = "phone")
      | Error e -> failf "expected No_such_field, got %s" (Log_deletion.string_of_error e));
      match Log_deletion.get_value t hash with
      | None -> failf "get_value missing sealed envelope"
      | Some env -> (
          check "stored envelope does not contain plaintext"
            (not (contains ~needle:secret_text env));
          (* Direct open_envelope round-trip. *)
          (match Log_deletion.open_envelope t ~entity:"e1" ~field:"email" ~envelope:env with
          | Ok plaintext -> check "open_envelope returned plaintext" (plaintext = secret_text)
          | Error e -> failf "open_envelope refused valid envelope: %s" (Log_deletion.string_of_error e));

          (* Relocated envelope: wrong entity and wrong field -> Bad_envelope. *)
          (match Log_deletion.open_envelope t ~entity:"e2" ~field:"email" ~envelope:env with
          | Ok _ -> failf "relocated envelope opened under wrong entity"
          | Error (Log_deletion.Bad_envelope _) -> ()
          | Error e -> failf "wrong entity expected Bad_envelope, got %s" (Log_deletion.string_of_error e));
          (match Log_deletion.open_envelope t ~entity:"e1" ~field:"phone" ~envelope:env with
          | Ok _ -> failf "relocated envelope opened under wrong field"
          | Error (Log_deletion.Bad_envelope _) -> ()
          | Error e -> failf "wrong field expected Bad_envelope, got %s" (Log_deletion.string_of_error e));

          (* Malformed envelope bytes -> Bad_envelope. *)
          (match Log_deletion.open_envelope t ~entity:"e1" ~field:"email" ~envelope:"not-an-envelope" with
          | Ok _ -> failf "garbage envelope opened"
          | Error (Log_deletion.Bad_envelope _) -> ()
          | Error e -> failf "garbage expected Bad_envelope, got %s" (Log_deletion.string_of_error e));
          (match
             Log_deletion.open_envelope t ~entity:"e1" ~field:"email"
               ~envelope:"midden-personal-v1:zzzz:1:00000000:aa:bb"
           with
          | Ok _ -> failf "non-hex envelope opened"
          | Error (Log_deletion.Bad_envelope _) -> ()
          | Error e -> failf "non-hex expected Bad_envelope, got %s" (Log_deletion.string_of_error e));

          (* Field-level tampering via envelope components. *)
          match String.split_on_char ':' env with
          | [ magic; author_hex; key_id; nonce; ct_hex; tag_hex ] ->
              let tampered_ct =
                String.concat ":" [ magic; author_hex; key_id; nonce; flip_first_hex ct_hex; tag_hex ]
              in
              (match Log_deletion.open_envelope t ~entity:"e1" ~field:"email" ~envelope:tampered_ct with
              | Ok _ -> failf "corrupted ciphertext opened"
              | Error (Log_deletion.Bad_envelope _) -> ()
              | Error e -> failf "corrupted ct expected Bad_envelope, got %s" (Log_deletion.string_of_error e));

              let tampered_tag =
                String.concat ":" [ magic; author_hex; key_id; nonce; ct_hex; flip_first_hex tag_hex ]
              in
              (match Log_deletion.open_envelope t ~entity:"e1" ~field:"email" ~envelope:tampered_tag with
              | Ok _ -> failf "corrupted tag opened"
              | Error (Log_deletion.Bad_envelope _) -> ()
              | Error e -> failf "corrupted tag expected Bad_envelope, got %s" (Log_deletion.string_of_error e));

              (* Unknown key_id -> Unknown_key. *)
              let unknown_kid =
                String.concat ":" [ magic; author_hex; "999"; nonce; ct_hex; tag_hex ]
              in
              (match Log_deletion.open_envelope t ~entity:"e1" ~field:"email" ~envelope:unknown_kid with
              | Ok _ -> failf "unknown key_id opened"
              | Error (Log_deletion.Unknown_key { author; key_id = kid }) ->
                  check "Unknown_key author" (author = "ada");
                  check "Unknown_key key_id" (kid = "999")
              | Error e -> failf "unknown key_id expected Unknown_key, got %s" (Log_deletion.string_of_error e));

              (* Unknown author in envelope -> Unknown_key. *)
              let unknown_auth =
                String.concat ":" [ magic; hex_of_string "ghost"; key_id; nonce; ct_hex; tag_hex ]
              in
              (match Log_deletion.open_envelope t ~entity:"e1" ~field:"email" ~envelope:unknown_auth with
              | Ok _ -> failf "unknown author envelope opened"
              | Error (Log_deletion.Unknown_key { author; key_id = kid }) ->
                  check "unknown author Unknown_key author" (author = "ghost");
                  check "unknown author Unknown_key key_id" (kid = key_id)
              | Error e -> failf "unknown author expected Unknown_key, got %s" (Log_deletion.string_of_error e));

              (* Rotate with the EXACT SAME secret and rewrite key_id "1" -> "2":
                 proves key_id itself is covered by the MAC tag. *)
              let t_rot = took "rotate same secret" (Log_deletion.rotate ~secret:"shared-secret" t "ada") in
              let swapped_kid =
                String.concat ":" [ magic; author_hex; "2"; nonce; ct_hex; tag_hex ]
              in
              (match Log_deletion.open_envelope t_rot ~entity:"e1" ~field:"email" ~envelope:swapped_kid with
              | Ok _ -> failf "swapped key_id opened under identical secret (key_id not in MAC)"
              | Error (Log_deletion.Bad_envelope _) -> ()
              | Error e -> failf "swapped key_id expected Bad_envelope, got %s" (Log_deletion.string_of_error e))
          | _ -> failf "unexpected envelope format: %S" env))

(* Key rotation + crypto-shredding: seal under v1, rotate to v2, seal under v2,
   verify both open; then excise -> BOTH v1 and v2 become Unreadable and both
   key versions are recorded in excisions. *)
let check_rotation_and_excision_shreds_all_versions () =
  let t = seed "ada" in
  let t = took "mint bob" (Log_deletion.mint ~secret:"bob-key" t "bob") in
  let shared, t = Log_deletion.put_value t "not-personal-doc" in
  let old_hash, t =
    match Log_deletion.seal t ~author:"ada" ~entity:"e1" ~field:"email" "v1-email@example.org" with
    | Ok pair -> pair
    | Error e ->
        failf "seal v1 refused: %s" (Log_deletion.string_of_error e);
        ("", t)
  in
  check "ring starts with key version 1" (Log_deletion.key_ids t "ada" = [ "1" ]);
  let t = took "rotate ada" (Log_deletion.rotate ~secret:"k2" t "ada") in
  check "rotate minted version 2 newest-first" (Log_deletion.key_ids t "ada" = [ "2"; "1" ]);
  (match Log_deletion.open_ t ~entity:"e1" ~field:"email" with
  | Ok plaintext -> check "rotation kept v1 payload readable" (plaintext = "v1-email@example.org")
  | Error e -> failf "open_ v1 refused after rotation: %s" (Log_deletion.string_of_error e));
  let new_hash, t =
    match Log_deletion.seal t ~author:"ada" ~entity:"e1" ~field:"phone" "+1-555-0100" with
    | Ok pair -> pair
    | Error e ->
        failf "seal v2 refused: %s" (Log_deletion.string_of_error e);
        ("", t)
  in
  check "seal after rotation stored a distinct value" (not (String.equal new_hash old_hash));
  check "v1 envelope remains in values" (Log_deletion.get_value t old_hash <> None);
  let t =
    match Log_deletion.seal t ~author:"bob" ~entity:"e2" ~field:"email" "bob@example.org" with
    | Ok (_, t) -> t
    | Error e ->
        failf "seal bob refused: %s" (Log_deletion.string_of_error e);
        t
  in
  let t = took "tombstone e1@1" (Log_deletion.tombstone t (spec ~seq:1 "e1" "ada")) in
  let t = took "tombstone e2@2" (Log_deletion.tombstone t (spec ~seq:2 "e2" "bob")) in

  (* Stale_seq on excise MUST leave ada's key ring completely intact. *)
  (match Log_deletion.excise t (spec ~seq:2 ~reason:"stale" "e1" "ada") with
  | Ok _ -> failf "stale seq on excise was accepted"
  | Error (Log_deletion.Stale_seq { entity; have; got }) ->
      check "excise Stale_seq entity" (entity = "e1");
      check "excise Stale_seq have" (have = 2);
      check "excise Stale_seq got" (got = 2);
      check "failed excise did not destroy ada" (not (Log_deletion.is_destroyed t "ada"));
      check "failed excise kept ada key_ids" (Log_deletion.key_ids t "ada" = [ "2"; "1" ]);
      check "failed excise kept excisions empty" (Log_deletion.excisions t = []);
      (match Log_deletion.open_ t ~entity:"e1" ~field:"email" with
      | Ok p -> check "failed excise kept v1 readable" (p = "v1-email@example.org")
      | Error e -> failf "failed excise broke open_: %s" (Log_deletion.string_of_error e))
  | Error e -> failf "excise stale expected Stale_seq, got %s" (Log_deletion.string_of_error e));

  (* Now excise ada with an explicit reason that omits "ada": tombstone reason
     must STILL name "ada" and preserve the caller's reason. *)
  let before = total (Log_deletion.commits t) in
  let before_chains = chains t in
  let t =
    took "excise ada"
      (Log_deletion.excise t (spec ~seq:3 ~reason:"GDPR erasure" "e1" "ada"))
  in
  let commits = Log_deletion.commits t in
  check "excise appended one commit row" (total commits = before + 1);
  check "excise preserved earlier chains" (take before (chains t) = before_chains);
  check "excise preserved shared non-personal value"
    (Log_deletion.get_value t shared = Some "not-personal-doc");
  check "excise marked ada destroyed" (Log_deletion.is_destroyed t "ada");
  check "excise cleared ada key_ids" (Log_deletion.key_ids t "ada" = []);
  check "excise recorded all destroyed key versions oldest-first"
    (Log_deletion.excisions t = [ ("ada", "1"); ("ada", "2") ]);
  (match List.nth_opt commits (total commits - 1) with
  | Some last ->
      check "excision row has head = None" (last.Log_commits.head = None);
      (match last.Log_commits.reason with
      | Some reason ->
          check "excision reason names ada" (contains ~needle:"ada" reason);
          check "excision reason keeps caller detail" (contains ~needle:"GDPR erasure" reason)
      | None -> failf "excision row has no reason")
  | None -> failf "excision row missing");

  (* Both v1 and v2 payloads must be Unreadable. *)
  (match Log_deletion.open_ t ~entity:"e1" ~field:"email" with
  | Ok p -> failf "v1 payload survived excision: %S" p
  | Error (Log_deletion.Unreadable { author; key_id }) ->
      check "v1 Unreadable author" (author = "ada");
      check "v1 Unreadable key_id" (key_id = "1")
  | Error e -> failf "v1 expected Unreadable, got %s" (Log_deletion.string_of_error e));
  (match Log_deletion.open_ t ~entity:"e1" ~field:"phone" with
  | Ok p -> failf "v2 payload survived excision: %S" p
  | Error (Log_deletion.Unreadable { author; key_id }) ->
      check "v2 Unreadable author" (author = "ada");
      check "v2 Unreadable key_id" (key_id = "2")
  | Error e -> failf "v2 expected Unreadable, got %s" (Log_deletion.string_of_error e));
  (* open_envelope on a shredded envelope also returns Unreadable. *)
  (match Log_deletion.get_value t old_hash with
  | Some env -> (
      match Log_deletion.open_envelope t ~entity:"e1" ~field:"email" ~envelope:env with
      | Error (Log_deletion.Unreadable { author = "ada"; key_id = "1" }) -> ()
      | Ok _ -> failf "open_envelope decrypted shredded v1 payload"
      | Error e -> failf "open_envelope shredded expected Unreadable, got %s" (Log_deletion.string_of_error e))
  | None -> failf "v1 envelope vanished after excision");

  (* Author isolation: bob's key and sealed payload survive ada's excision. *)
  check "excise did not destroy bob" (not (Log_deletion.is_destroyed t "bob"));
  (match Log_deletion.open_ t ~entity:"e2" ~field:"email" with
  | Ok plaintext -> check "bob payload survived ada excision" (plaintext = "bob@example.org")
  | Error e -> failf "bob payload broke after ada excision: %s" (Log_deletion.string_of_error e));

  (* Subsequent operations under destroyed ada return Key_destroyed. *)
  (match Log_deletion.seal t ~author:"ada" ~entity:"e1" ~field:"notes" "later" with
  | Ok _ -> failf "seal under destroyed key accepted"
  | Error (Log_deletion.Key_destroyed author) -> check "seal Key_destroyed author" (author = "ada")
  | Error e -> failf "seal expected Key_destroyed, got %s" (Log_deletion.string_of_error e));
  (match Log_deletion.rotate t "ada" with
  | Ok _ -> failf "rotate under destroyed key accepted"
  | Error (Log_deletion.Key_destroyed author) -> check "rotate Key_destroyed author" (author = "ada")
  | Error e -> failf "rotate expected Key_destroyed, got %s" (Log_deletion.string_of_error e));
  (match Log_deletion.excise t (spec ~seq:4 "e1" "ada") with
  | Ok _ -> failf "second excise of ada accepted"
  | Error (Log_deletion.Key_destroyed author) -> check "excise Key_destroyed author" (author = "ada")
  | Error e -> failf "second excise expected Key_destroyed, got %s" (Log_deletion.string_of_error e));

  (* Excise bob with reason = None -> default reason names bob; also verify
     multi-entity global chain and Log_refs.rebuild after tombstones + excisions. *)
  let t = took "excise bob" (Log_deletion.excise t (spec ~seq:4 "e2" "bob")) in
  let commits = Log_deletion.commits t in
  (match List.nth_opt commits (total commits - 1) with
  | Some last -> (
      match last.Log_commits.reason with
      | Some r -> check "default excision reason names bob" (contains ~needle:"bob" r)
      | None -> failf "default excision reason is None")
  | None -> failf "bob excision row missing");

  verify_global_commit_chain "excision" commits;

  (* Rebuild derived refs via Log_refs.rebuild (from reversed heads) and compare
     against incremental Log_refs.advance. *)
  let heads =
    List.map
      (fun (c : Log_commits.t) ->
        Log_refs.{ entity = c.entity; head = c.head; schema = c.schema; seq = c.seq })
      commits
  in
  let incremental =
    List.fold_left
      (fun acc h ->
        match Log_refs.advance acc h with
        | Ok refs -> refs
        | Error e ->
            failf "Log_refs.advance failed: %s" (Log_refs.string_of_error e);
            acc)
      Log_refs.empty heads
  in
  match Log_refs.rebuild (List.rev heads) with
  | Error e -> failf "Log_refs.rebuild failed: %s" (Log_refs.string_of_error e)
  | Ok rebuilt ->
      check "Log_refs.rebuild matches incremental fold"
        (Log_refs.fold rebuilt = Log_refs.fold incremental);
      check "Log_refs.find e1 after excision"
        (Log_refs.find rebuilt "e1"
        = Some Log_refs.{ entity = "e1"; head = None; schema = None; seq = 3 });
      check "Log_refs.find e2 after excision"
        (Log_refs.find rebuilt "e2"
        = Some Log_refs.{ entity = "e2"; head = None; schema = None; seq = 4 })

(* Direct destroy: Unknown_author, success, idempotence, and crypto-shredding. *)
let check_direct_destroy_and_unknown_author () =
  let empty = Log_deletion.empty in
  check "empty has no authors" (Log_deletion.authors empty = []);
  check "empty has no commits" (Log_deletion.commits empty = []);
  check "empty has no values" (Log_deletion.values empty = []);
  (match Log_deletion.seal empty ~author:"nobody" ~entity:"e1" ~field:"email" "x" with
  | Ok _ -> failf "seal invented a key ring"
  | Error (Log_deletion.Unknown_author author) -> check "seal Unknown_author" (author = "nobody")
  | Error e -> failf "seal expected Unknown_author, got %s" (Log_deletion.string_of_error e));
  (match Log_deletion.rotate empty "nobody" with
  | Ok _ -> failf "rotate invented a key ring"
  | Error (Log_deletion.Unknown_author author) -> check "rotate Unknown_author" (author = "nobody")
  | Error e -> failf "rotate expected Unknown_author, got %s" (Log_deletion.string_of_error e));
  (match Log_deletion.destroy empty "nobody" with
  | Ok _ -> failf "destroy invented a key ring"
  | Error (Log_deletion.Unknown_author author) -> check "destroy Unknown_author" (author = "nobody")
  | Error e -> failf "destroy expected Unknown_author, got %s" (Log_deletion.string_of_error e));
  (match Log_deletion.excise empty (spec ~seq:1 "e1" "nobody") with
  | Ok _ -> failf "excise invented a key ring"
  | Error (Log_deletion.Unknown_author author) -> check "excise Unknown_author" (author = "nobody")
  | Error e -> failf "excise expected Unknown_author, got %s" (Log_deletion.string_of_error e));

  let t = seed "ada" in
  let t = took "rotate ada" (Log_deletion.rotate ~secret:"k2" t "ada") in
  let t =
    match Log_deletion.seal t ~author:"ada" ~entity:"e1" ~field:"email" "direct@example.org" with
    | Ok (_, t) -> t
    | Error e ->
        failf "seal refused: %s" (Log_deletion.string_of_error e);
        t
  in
  let t = took "destroy ada" (Log_deletion.destroy t "ada") in
  check "destroy marked ada destroyed" (Log_deletion.is_destroyed t "ada");
  check "destroy cleared key_ids" (Log_deletion.key_ids t "ada" = []);
  check "destroy recorded all versions"
    (Log_deletion.excisions t = [ ("ada", "1"); ("ada", "2") ]);
  (match Log_deletion.open_ t ~entity:"e1" ~field:"email" with
  | Error (Log_deletion.Unreadable { author = "ada"; key_id = "2" }) -> ()
  | Ok _ -> failf "destroy left payload readable"
  | Error e -> failf "destroy open_ expected Unreadable, got %s" (Log_deletion.string_of_error e));
  (* Idempotence: second destroy returns Ok without duplicating excisions. *)
  let t2 = took "destroy ada again" (Log_deletion.destroy t "ada") in
  check "second destroy is idempotent on excisions"
    (Log_deletion.excisions t2 = [ ("ada", "1"); ("ada", "2") ]);
  check "destroy does not append commits" (Log_deletion.commits t2 = [])

let () =
  check_tombstone_and_global_chain ();
  check_mint_and_authors ();
  check_seal_and_open_envelope ();
  check_rotation_and_excision_shreds_all_versions ();
  check_direct_destroy_and_unknown_author ();
  if !failures = 0 then print_string "log-deletion-conformance: ok\n"
  else begin
    Printf.printf "log-deletion-conformance: %d failure(s)\n" !failures;
    exit 1
  end
