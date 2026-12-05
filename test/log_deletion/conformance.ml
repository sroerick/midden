(* Independent conformance suite for Midden.Log_deletion
   (spec.midden.borg.log#log/deletion).

   Black-box: every case goes through [tombstone] / [excise] / [seal] /
   [open_] / [rotate] / [commits] / [values] only and asserts error
   constructors, never message text. Two invariants are the point of the
   leaf: an ordinary delete keeps every earlier commit row and its chain
   hash, and an excision makes a :personal payload unreadable while the
   commit rows and the shared non-personal values survive and the excision
   itself is visible in the log. *)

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
      at = Printf.sprintf "2026-12-02T00:00:%02dZ" seq;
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

let took label result =
  match result with
  | Ok value -> value
  | Error e ->
      failf "%s: unexpected error %s" label (Log_deletion.string_of_error e);
      Log_deletion.empty

let seed author =
  took "mint" (Log_deletion.mint ~secret:"seed-key" Log_deletion.empty author)

(* An ordinary delete appends a tombstone, keeps every earlier commit and its
   chain hash, keeps the shared values, and a stale seq is still refused. *)
let check_tombstone_preserves_history () =
  let t = took "mint" (Log_deletion.mint ~secret:"k1" Log_deletion.empty "ada") in
  let value_hash, t = Log_deletion.put_value t "shared-doc-bytes" in
  check "put_value did not return a 64-hex hash" (String.length value_hash = 64);
  check "put_value is not idempotent by hash"
    (let again, t = Log_deletion.put_value t "shared-doc-bytes" in
     String.equal again value_hash && total (Log_deletion.values t) = 1);
  let t = took "first commit" (Log_deletion.tombstone t (spec ~seq:1 "e1" "ada")) in
  let t = took "second commit" (Log_deletion.tombstone t (spec ~seq:2 "e1" "ada")) in
  check "the tombstones were not appended" (total (Log_deletion.commits t) = 2);
  let before_chains = chains t in
  let before_seqs = seqs t in
  let t = took "delete" (Log_deletion.tombstone t (spec ~seq:3 ~reason:"delete" "e1" "ada")) in
  let commits = Log_deletion.commits t in
  check "delete did not append exactly one row" (total commits = 3);
  check "delete dropped or reordered the earlier chain hashes"
    (take 2 (chains t) = before_chains);
  check "delete dropped the earlier seqs" (take 2 (seqs t) = before_seqs);
  (match List.nth_opt commits 2 with
  | Some last ->
      check "the tombstone does not carry head = None" (last.Log_commits.head = None);
      check "the tombstone did not record the reason"
        (last.Log_commits.reason = Some "delete");
      check "the tombstone was not chained over the previous row"
        (String.length last.Log_commits.chain = 64)
  | None -> failf "the tombstone row is missing");
  check "delete removed a shared value"
    (Log_deletion.get_value t value_hash = Some "shared-doc-bytes");
  (match Log_deletion.tombstone t (spec ~seq:3 "e1" "ada") with
  | Ok _ -> failf "a stale seq was accepted after a delete"
  | Error (Log_deletion.Stale_seq { entity; have; got }) ->
      check "Stale_seq named the wrong entity" (entity = "e1");
      check "Stale_seq reported the wrong have" (have = 3);
      check "Stale_seq reported the wrong got" (got = 3)
  | Error e -> failf "expected Stale_seq, got %s" (Log_deletion.string_of_error e))

(* A personal payload round-trips under the author's active key, and reading
   a field that was never sealed is refused by name. *)
let check_seal_open () =
  let t = seed "ada" in
  match Log_deletion.seal t ~author:"ada" ~entity:"e1" ~field:"email" "ada@example.org" with
  | Error e -> failf "seal refused: %s" (Log_deletion.string_of_error e)
  | Ok (hash, t) ->
      check "the sealed payload is not a 64-hex value" (String.length hash = 64);
      check "the values table does not hold the sealed payload"
        (List.mem hash (Log_deletion.values t));
      (match Log_deletion.open_ t ~entity:"e1" ~field:"email" with
      | Error e -> failf "open_ refused: %s" (Log_deletion.string_of_error e)
      | Ok plaintext ->
          check "open_ did not return the plaintext" (plaintext = "ada@example.org"));
      (match Log_deletion.open_ t ~entity:"e1" ~field:"phone" with
      | Ok _ -> failf "open_ invented an unsealed field"
      | Error (Log_deletion.No_such_field { entity; field }) ->
          check "No_such_field named the wrong entity" (entity = "e1");
          check "No_such_field named the wrong field" (field = "phone")
      | Error e -> failf "expected No_such_field, got %s" (Log_deletion.string_of_error e))

(* Key rotation: an envelope sealed under version 1 still opens after the
   author rotates, and a new payload uses a fresh version. *)
let check_rotation_keeps_old_payloads () =
  let t = seed "ada" in
  match Log_deletion.seal t ~author:"ada" ~entity:"e1" ~field:"email" "old" with
  | Error e -> failf "seal refused: %s" (Log_deletion.string_of_error e)
  | Ok (old_hash, t) ->
      check "the ring starts with one key version" (Log_deletion.key_ids t "ada" = [ "1" ]);
      let t = took "rotate" (Log_deletion.rotate ~secret:"k2" t "ada") in
      check "rotate did not mint a second key version"
        (total (Log_deletion.key_ids t "ada") = 2);
      check "rotate dropped the original key version"
        (List.mem "1" (Log_deletion.key_ids t "ada"));
      (match Log_deletion.open_ t ~entity:"e1" ~field:"email" with
      | Ok plaintext -> check "rotation orphaned the old payload" (plaintext = "old")
      | Error e -> failf "open_ refused after rotation: %s" (Log_deletion.string_of_error e));
      (match Log_deletion.seal t ~author:"ada" ~entity:"e1" ~field:"phone" "new" with
      | Error e -> failf "seal refused after rotation: %s" (Log_deletion.string_of_error e)
      | Ok (new_hash, t) ->
          check "sealing after rotation did not store a fresh value"
            (not (String.equal new_hash old_hash));
          check "rotation dropped the old envelope value"
            (Log_deletion.get_value t old_hash <> None));
      (match Log_deletion.rotate t "nobody" with
      | Ok _ -> failf "rotate invented a key ring"
      | Error (Log_deletion.Unknown_author _) -> ()
      | Error e -> failf "expected Unknown_author, got %s" (Log_deletion.string_of_error e))

(* Excision: the commit rows survive, the shared non-personal value survives,
   the personal payload becomes unreadable, and the excision is visible. *)
let check_excision_is_crypto_shredding () =
  let t = seed "ada" in
  let shared, t = Log_deletion.put_value t "not-personal" in
  let t = took "mint bob" (Log_deletion.mint ~secret:"kb" t "bob") in
  let t = took "first commit" (Log_deletion.tombstone t (spec ~seq:1 "e1" "ada")) in
  let t =
    match Log_deletion.seal t ~author:"ada" ~entity:"e1" ~field:"email" "secret@example.org" with
    | Ok (_, t) -> t
    | Error e ->
        failf "seal refused: %s" (Log_deletion.string_of_error e);
        t
  in
  let before = total (Log_deletion.commits t) in
  let before_chains = chains t in
  let t = took "excise" (Log_deletion.excise t (spec ~seq:2 "e1" "ada")) in
  let commits = Log_deletion.commits t in
  check "excision dropped a commit row" (total commits = before + 1);
  check "excision dropped an earlier chain hash"
    (take before (chains t) = before_chains);
  check "excision removed the shared non-personal value"
    (Log_deletion.get_value t shared = Some "not-personal");
  check "excision destroyed the wrong author key" (Log_deletion.is_destroyed t "ada");
  check "excision destroyed an unrelated author key"
    (not (Log_deletion.is_destroyed t "bob"));
  check "excision left a key version behind" (Log_deletion.key_ids t "ada" = []);
  check "excision was not recorded"
    (total (Log_deletion.excisions t) = 1
    && fst (List.hd (Log_deletion.excisions t)) = "ada");
  (match List.nth_opt commits (total commits - 1) with
  | Some last ->
      check "the excision row does not carry head = None" (last.Log_commits.head = None);
      (match last.Log_commits.reason with
      | Some reason ->
          check "the excision row does not name the author"
            (contains ~needle:"ada" reason)
      | None -> failf "the excision row carries no reason")
  | None -> failf "the excision row is missing");
  (match Log_deletion.open_ t ~entity:"e1" ~field:"email" with
  | Ok plaintext -> failf "the personal payload survived excision: %S" plaintext
  | Error (Log_deletion.Unreadable { author; key_id }) ->
      check "Unreadable named the wrong author" (author = "ada");
      check "Unreadable named no key version" (String.length key_id > 0)
  | Error e -> failf "expected Unreadable, got %s" (Log_deletion.string_of_error e));
  (match Log_deletion.seal t ~author:"ada" ~entity:"e1" ~field:"phone" "later" with
  | Ok _ -> failf "sealing under a destroyed key was accepted"
  | Error (Log_deletion.Key_destroyed author) ->
      check "Key_destroyed named the wrong author" (author = "ada")
  | Error e -> failf "expected Key_destroyed, got %s" (Log_deletion.string_of_error e));
  (match Log_deletion.excise t (spec ~seq:3 "e1" "ada") with
  | Ok _ -> failf "a second excision of the same author was accepted"
  | Error (Log_deletion.Key_destroyed _) -> ()
  | Error e -> failf "expected Key_destroyed, got %s" (Log_deletion.string_of_error e));
  (match Log_deletion.rotate t "ada" with
  | Ok _ -> failf "rotation was accepted on a destroyed key"
  | Error (Log_deletion.Key_destroyed _) -> ()
  | Error e -> failf "expected Key_destroyed, got %s" (Log_deletion.string_of_error e))

(* An unknown author has no key ring, so nothing can be sealed or excised. *)
let check_unknown_author () =
  let t = Log_deletion.empty in
  (match Log_deletion.seal t ~author:"nobody" ~entity:"e1" ~field:"email" "x" with
  | Ok _ -> failf "seal invented a key ring"
  | Error (Log_deletion.Unknown_author author) ->
      check "Unknown_author named the wrong author" (author = "nobody")
  | Error e -> failf "expected Unknown_author, got %s" (Log_deletion.string_of_error e));
  (match Log_deletion.excise t (spec ~seq:1 "e1" "nobody") with
  | Ok _ -> failf "excise invented a key ring"
  | Error (Log_deletion.Unknown_author _) -> ()
  | Error e -> failf "expected Unknown_author, got %s" (Log_deletion.string_of_error e));
  check "empty has no authors" (Log_deletion.authors t = []);
  check "empty has no commits" (Log_deletion.commits t = []);
  check "empty has no values" (Log_deletion.values t = [])

(* The envelope is bound to the entity it was sealed for: it does not open
   under another entity's name. *)
let check_envelope_is_key_bound () =
  let t = seed "ada" in
  match Log_deletion.seal t ~author:"ada" ~entity:"e1" ~field:"email" "bound" with
  | Error e -> failf "seal refused: %s" (Log_deletion.string_of_error e)
  | Ok (_, t) -> (
      match Log_deletion.open_ t ~entity:"e2" ~field:"email" with
      | Ok _ -> failf "an envelope opened for another entity"
      | Error (Log_deletion.No_such_field _) -> ()
      | Error e -> failf "expected No_such_field, got %s" (Log_deletion.string_of_error e))

let () =
  check_tombstone_preserves_history ();
  check_seal_open ();
  check_rotation_keeps_old_payloads ();
  check_excision_is_crypto_shredding ();
  check_unknown_author ();
  check_envelope_is_key_bound ();
  if !failures = 0 then print_string "log-deletion-conformance: ok\n"
  else Printf.printf "log-deletion-conformance: %d failure(s)\n" !failures
