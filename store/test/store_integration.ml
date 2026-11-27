(* Integration tests for the durable M1 write path. These require a live
   Postgres; without MIDDEN_TEST_PG=1 the suite prints SKIP and exits 0 so
   pure unit tests never need a database. scripts/dev.sh start-pg boots
   the isolated midden cluster on :5438. *)

open Midden
open Midden_store

let failures = ref 0

let failf fmt =
  Printf.ksprintf
    (fun message ->
      incr failures;
      Printf.printf "store-integration: FAIL %s\n" message)
    fmt

let atom value = Csexp.Atom value
let form values = Csexp.List values

let expect_ok label = function
  | Ok value -> value
  | Error error ->
      failf "%s: %s" label (Store.string_of_error error);
      exit 1

let expect_schema_ok label = function
  | Ok value -> value
  | Error error ->
      failf "%s: %s" label (Schema.string_of_error error);
      exit 1

let check label condition =
  if not condition then failf "%s" label

let entity = "00000000-0000-4000-8000-000000000001"
let entity_upper = "00000000-0000-4000-8000-0000000000A1"
let entity_upper_canonical = "00000000-0000-4000-8000-0000000000a1"
let entity_kitchen = "00000000-0000-4000-8000-000000000002"
let lane = "00000000-0000-4000-8000-0000000000aa"

let card_schema =
  form
    [ atom "schema"; atom "card"; form [ atom "version"; atom "1" ];
      form
        [ atom "fields";
          form [ atom "lane"; atom ":ref"; atom "lane" ];
          form [ atom "owner-email"; atom ":string"; atom ":personal" ];
          form [ atom "priority"; atom ":int" ];
          form [ atom "title"; atom ":string" ] ] ]

let document ?(title = "first card") ?(priority = "2") ?(lane = lane) () =
  (* Byte-sorted keys: lane, owner-email, priority, title. *)
  form
    [ form [ atom "lane"; atom lane ];
      form [ atom "owner-email"; atom "owner@example.invalid" ];
      form [ atom "priority"; atom priority ];
      form [ atom "title"; atom title ] ]

let kitchen_schema =
  form
    [ atom "schema"; atom "kitchen"; form [ atom "version"; atom "1" ];
      form
        [ atom "fields";
          form [ atom "active"; atom ":bool" ];
          form [ atom "blob"; atom ":bytes" ];
          form [ atom "labels"; atom ":list"; atom ":string" ];
          form [ atom "notes"; atom ":string"; atom ":optional" ];
          form [ atom "seen"; atom ":time" ];
          form [ atom "title"; atom ":string" ] ] ]

let kitchen_document =
  (* Byte-sorted keys: active, blob, labels, notes, seen, title. *)
  form
    [ form [ atom "active"; atom "true" ];
      form [ atom "blob"; atom "raw-bytes" ];
      form [ atom "labels"; form [ atom "a"; atom "b" ] ];
      form [ atom "notes"; atom "still required" ];
      form [ atom "seen"; atom "2026-11-27T12:00:00Z" ];
      form [ atom "title"; atom "kitchen sink" ] ]

let int_of_row row index =
  Int64.to_int (Pgx.Value.to_int64_exn (List.nth row index))

let cell row index = Pgx.Value.to_string (List.nth row index)
let text_of_row row index = Pgx.Value.to_string_exn (List.nth row index)
let bool_of_row row index = Pgx.Value.to_bool_exn (List.nth row index)

let default_rows db =
  Db.q db
    "SELECT title, priority, author, seq, to_char(at AT TIME ZONE 'UTC', \
     'YYYY-MM-DD\"T\"HH24:MI:SS\"Z\"') FROM card ORDER BY entity"
  |> List.map (fun row ->
         ( cell row 0, int_of_row row 1, cell row 2, int_of_row row 3,
           cell row 4 ))

let kitchen_rows db =
  Db.q db
    "SELECT active, convert_from(blob, 'UTF8'), array_to_string(labels, ','), \
     to_char(seen AT TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS\"Z\"'), \
     title, notes, author FROM kitchen ORDER BY entity"
  |> List.map (fun row ->
         ( bool_of_row row 0, cell row 1, cell row 2, cell row 3, cell row 4,
           cell row 5, cell row 6 ))

let clean_database db =
  Db.q_unit db "DROP TABLE IF EXISTS card, kitchen CASCADE";
  Db.q_unit db "TRUNCATE midden_commits, midden_heads, midden_schema_refs, \
                midden_values CASCADE"

let count_commits db =
  match Db.q db "SELECT count(*) FROM midden_commits" with
  | [ row ] -> int_of_row row 0
  | _ -> failwith "count_commits"

let count_values db =
  match Db.q db "SELECT count(*) FROM midden_values" with
  | [ row ] -> int_of_row row 0
  | _ -> failwith "count_values"

let max_seq db =
  match Db.q db "SELECT COALESCE(MAX(seq), 0) FROM midden_commits" with
  | [ row ] -> int_of_row row 0
  | _ -> failwith "max_seq"

let store_counts db = (count_commits db, max_seq db, count_values db)

let global_commits db =
  Db.q db
    "SELECT c.seq, c.entity::text, c.prev, c.head, c.schema, c.author, \
     c.actor, c.reason, c.tx::text, to_char(c.at AT TIME ZONE 'UTC', \
     'YYYY-MM-DD\"T\"HH24:MI:SS\"Z\"'), c.chain FROM midden_commits c \
     ORDER BY c.seq"
  |> List.map (fun row ->
         {
           Log_commits.seq = int_of_row row 0;
           entity = text_of_row row 1;
           prev = cell row 2;
           head = cell row 3;
           schema = cell row 4;
           author = text_of_row row 5;
           actor = cell row 6;
           reason = cell row 7;
           tx = text_of_row row 8;
           at = text_of_row row 9;
           chain = text_of_row row 10;
         })

(* Verify the GLOBAL chain, not one entity's history. Each stored row must
   also round-trip through the canonical commit reader. *)
let check_global_log label db =
  let previous = ref None in
  List.iter
    (fun (commit : Log_commits.t) ->
      let expected =
        Log_commits.chain_hash ~prev_chain:!previous ~entity:commit.entity
          ~prev:commit.prev ~head:commit.head ~schema:commit.schema
          ~author:commit.author ~actor:commit.actor ~reason:commit.reason
          ~tx:commit.tx ~at:commit.at
      in
      if expected <> commit.chain then
        failf "%s: seq %d does not match its stored chain" label commit.seq;
      (match
         Log_commits.of_record ~prev_chain:!previous
           (Log_commits.to_record commit)
       with
      | Ok parsed when parsed = commit -> ()
      | Ok _ -> failf "%s: seq %d changed in the canonical reader" label commit.seq
      | Error error ->
          failf "%s: seq %d is not canonical: %s" label commit.seq
            (Log_commits.string_of_error error));
      previous := Some commit.chain)
    (global_commits db)

let run ~clock () =
  let config = Store.config_from_env () in
  let db = Db.init config in
  Db.bootstrap db;
  clean_database db;
  let store = Store.connect ~size:2 config in
  check "Postgres ping failed" (Store.ping store = ());

  let schema = expect_ok "register card v1" (Store.register_schema store card_schema) in
  let parsed = expect_schema_ok "parse the card schema" (Schema.of_csexp card_schema) in
  let expected_hash = Borge_binding.schema_hash parsed in
  check "the registered schema hash is not canonical" (schema.Store.hash = expected_hash);
  let again = expect_ok "register the same schema twice" (Store.register_schema store card_schema) in
  check "register was not idempotent" (again.hash = schema.hash);

  let first =
    expect_ok "write the first card"
      (Store.put store ~entity ~prev:None ~schema:schema.hash ~author:"alice"
         ~reason:"card.1" (document ()))
  in
  check "the first commit is not seq 1" (first.seq = 1);
  let read = expect_ok "read the first card" (Store.get store ~entity) in
  (match read with
  | None -> failf "the first card was not readable"
  | Some stored ->
      check "get returned the wrong title"
        (stored.document = document ());
      check "get lost the author" (stored.author = "alice");
      check "get lost the reason" (stored.reason = Some "card.1"));
  let history = expect_ok "read the first history" (Store.history store ~entity) in
  check "history did not show one commit" (List.length history = 1);
  check_global_log "the first commit" db;
  check "get invented an entity"
    (expect_ok "read a missing entity"
       (Store.get store ~entity:"00000000-0000-4000-8000-000000000099")
    = None);

  (* The default view is a real typed table, keeps personal fields out,
     and is updated in the write transaction. *)
  let rows =
    Db.q ~params:[ Pgx.Value.of_string entity ] db
      "SELECT title, priority, author, seq, to_char(at AT TIME ZONE 'UTC', \
       'YYYY-MM-DD\"T\"HH24:MI:SS\"Z\"') FROM card WHERE entity = $1::uuid"
  in
  (match rows with
  | [ row ] ->
      check "the default view lost the title" (cell row 0 = Some "first card");
      check "the default view lost priority" (int_of_row row 1 = 2);
      check "the default view lost the author" (cell row 2 = Some "alice");
      check "the default view lost the seq" (int_of_row row 3 = 1);
      check "the default view lost the commit time" (cell row 4 = Some first.at)
  | _ -> failf "the default view has %d rows" (List.length rows));
  let personal_columns =
    Db.q db
      "SELECT column_name FROM information_schema.columns WHERE table_name = \
       'card' AND column_name = 'owner-email'"
  in
  check "the default view projected a personal field" (personal_columns = []);

  let second =
    expect_ok "write the second card"
      (Store.put store ~entity ~prev:(Some first.head) ~schema:schema.hash
         ~author:"alice" ~actor:"" ~reason:"card.2"
         (document ~title:"second card" ()))
  in
  check "the second commit is not seq 2" (second.seq = 2);
  (match expect_ok "read the updated card" (Store.get store ~entity) with
  | Some stored ->
      check "get did not return the update"
        (stored.document = document ~title:"second card" ());
      check "an empty actor was stored instead of None" (stored.actor = None)
  | None -> failf "the updated card disappeared");
  (match Store.put store ~entity ~prev:(Some first.head) ~schema:schema.hash
           ~author:"mallory" (document ~title:"stale write" ()) with
  | Error (Store.Conflict (Some head)) when head = second.head -> ()
  | Error error -> failf "a stale write failed with %s" (Store.string_of_error error)
  | Ok _ -> failf "a stale write was accepted");
  check "a conflict changed history"
    (List.length (expect_ok "history after conflict" (Store.history store ~entity)) = 2);

  (* A non-canonical UUID spelling is normalized before it reaches the
     chain, and an empty reason is stored as absent. *)
  let upper =
    expect_ok "write an uppercase entity"
      (Store.put store ~entity:entity_upper ~prev:None ~schema:schema.hash
         ~author:"upper" ~reason:"" (document ~title:"upper" ()))
  in
  (match expect_ok "read the uppercase entity" (Store.get store ~entity:entity_upper) with
  | Some stored ->
      check "the entity spelling was not canonicalized"
        (stored.entity = entity_upper_canonical);
      check "an empty reason was stored instead of None"
        (stored.reason = None)
  | None -> failf "the uppercase entity was not readable");
  check "the uppercase entity got the wrong seq" (upper.seq = 3);
  check_global_log "after the uppercase write" db;

  (* A second schema proves multi-entity and multi-schema replay, plus the
     bool/list/time/bytes default-view mappings. *)
  let kitchen = expect_ok "register kitchen" (Store.register_schema store kitchen_schema) in
  let kitchen_receipt =
    expect_ok "write the kitchen row"
      (Store.put store ~entity:entity_kitchen ~prev:None ~schema:kitchen.hash
         ~author:"bob" kitchen_document)
  in
  check "the kitchen row got the wrong seq" (kitchen_receipt.seq = 4);
  (match kitchen_rows db with
  | [ (active, blob, labels, seen, title, notes, author) ] ->
      check "the bool mapping is wrong" active;
      check "the bytes mapping is wrong" (blob = Some "raw-bytes");
      check "the list mapping is wrong" (labels = Some "a,b");
      check "the time mapping is wrong" (seen = Some "2026-11-27T12:00:00Z");
      check "the kitchen title is wrong" (title = Some "kitchen sink");
      check "the optional string mapping is wrong" (notes = Some "still required");
      check "the kitchen author is wrong" (author = Some "bob")
  | rows -> failf "the kitchen view has %d rows" (List.length rows));

  (* The default view is a derived table: deleting its rows and folding
     live heads back through the projection reproduces it exactly. *)
  let view_before = default_rows db in
  check "the card default view did not see both entities"
    (List.length view_before = 2);
  Db.q_unit db "DELETE FROM card";
  check "the default-view delete did not take effect" (default_rows db = []);
  expect_ok "rebuild the default view"
    (Store.rebuild_default_view store ~schema:schema.hash);
  check "rebuilding the default view did not reproduce it"
    (default_rows db = view_before);
  let kitchen_before = kitchen_rows db in
  Db.q_unit db "DELETE FROM kitchen";
  expect_ok "rebuild the kitchen view"
    (Store.rebuild_default_view store ~schema:kitchen.hash);
  check "rebuilding kitchen did not reproduce it" (kitchen_rows db = kitchen_before);

  (* Refused writes leave no commit, consume no seq, and add no value. *)
  let refused label expected counts_before result =
    (match (expected, result) with
    | "invalid", Error (Store.Invalid_document (Schema.Bad_document _)) -> ()
    | "author", Error (Store.Bad_attribution _) -> ()
    | "schema", Error (Store.Schema_change _) -> ()
    | "postgres", Error (Store.Postgres _) -> ()
    | _, Error error ->
        failf "%s failed with %s" label (Store.string_of_error error)
    | _, Ok _ -> failf "%s was accepted" label);
    check (label ^ " changed the stored counts")
      (store_counts db = counts_before)
  in
  let before_refusals = store_counts db in
  refused "a non-integer document" "invalid" before_refusals
    (Store.put store ~entity ~prev:(Some second.head) ~schema:schema.hash
       ~author:"alice" (document ~priority:"not-an-int" ()));
  refused "an oversized int" "invalid" before_refusals
    (Store.put store ~entity ~prev:(Some second.head) ~schema:schema.hash
       ~author:"alice" (document ~priority:"999999999999999999999999" ()));
  refused "an empty author" "author" before_refusals
    (Store.put store ~entity ~prev:(Some second.head) ~schema:schema.hash
       ~author:"" (document ()));
  refused "a cross-schema update" "schema" before_refusals
    (Store.put store ~entity ~prev:(Some second.head) ~schema:kitchen.hash
       ~author:"alice" kitchen_document);

  (* A failure during default-view maintenance must roll back the commit,
     its value, the head, and the sequence allocation. *)
  refused "a bad reference UUID" "postgres" before_refusals
    (Store.put store ~entity ~prev:(Some second.head) ~schema:schema.hash
       ~author:"alice" (document ~lane:"not-a-uuid" ()));
  (match expect_ok "read after rollback" (Store.get store ~entity) with
  | Some stored -> check "the rollback changed the head" (stored.seq = second.seq)
  | None -> failf "the rollback removed the live card");

  (* A second connection sees the same durable state, standing in for a
     process restart. *)
  let restarted = Store.connect config in
  (match expect_ok "read after reconnect" (Store.get restarted ~entity) with
  | Some stored -> check "a reconnect did not see the commit" (stored.seq = second.seq)
  | None -> failf "a reconnect lost the card");

  (* F1: heads can be dropped and rebuilt from commits alone. *)
  let before = expect_ok "heads before rebuild" (Store.heads store) in
  Db.q_unit db "DELETE FROM midden_heads";
  check "the heads delete did not take effect"
    (expect_ok "heads after delete" (Store.heads store) = []);
  expect_ok "rebuild heads" (Store.rebuild_heads store);
  let after = expect_ok "heads after rebuild" (Store.heads store) in
  check "rebuilding heads did not reproduce the index" (before = after);

  (* Concurrent writers: exactly one wins and one gets the current head. *)
  let current = expect_ok "read the head for concurrency" (Store.head store ~entity) in
  let prev =
    match current with
    | Some head -> head.head
    | None -> failf "the concurrency test has no head"; None
  in
  let write label title =
    Store.put store ~entity ~prev ~schema:schema.hash ~author:label
      ~reason:"race" (document ~title ())
  in
  let left = ref None and right = ref None in
  Eio.Fiber.both
    (fun () -> left := Some (write "left" "left wins"))
    (fun () -> right := Some (write "right" "right wins"));
  let results = [ Option.get !left; Option.get !right ] in
  let wins = List.filter (function Ok _ -> true | Error _ -> false) results in
  let conflicts =
    List.filter
      (function Error (Store.Conflict _) -> true | _ -> false)
      results
  in
  check "the write race did not have exactly one winner" (List.length wins = 1);
  check "the write race did not have exactly one conflict" (List.length conflicts = 1);
  let final_history = expect_ok "read final history" (Store.history store ~entity) in
  check "the write race did not add exactly one commit" (List.length final_history = 3);
  check_global_log "the final log" db;

  (* A cancelled waiter must not poison the pool mutex. *)
  let one = Db.init ~size:1 config in
  let timed_out =
    Db.with_pool one (fun _ ->
        match
          Eio.Time.with_timeout clock 0.05 (fun () ->
              Db.with_pool one (fun _ -> Ok ()))
        with
        | Error `Timeout -> true
        | Ok () -> false)
  in
  check "the pool never made the test waiter time out" timed_out;
  let recovered =
    match
      Eio.Time.with_timeout clock 1.0 (fun () ->
          Db.with_pool one (fun _ -> Ok true))
    with
    | Ok true -> true
    | Ok false | Error `Timeout -> false
  in
  check "the pool deadlocked after a waiter was cancelled" recovered;

  (* Declared M1 limits fail closed: a jsonb mapping with no defined
     document representation, and a same-name schema replacement before
     rebuild-and-swap exists. *)
  let unlimited =
    form
      [ atom "schema"; atom "unlimited"; form [ atom "version"; atom "1" ];
        form [ atom "fields"; form [ atom "body"; atom ":any" ] ] ]
  in
  (match Store.register_schema store unlimited with
  | Error (Store.Unsupported_default_view _) -> ()
  | Error error -> failf "a jsonb default view failed with %s" (Store.string_of_error error)
  | Ok _ -> failf "a jsonb default view was registered");
  check "a refused registration left a schema ref"
    (Db.q db
       "SELECT name FROM midden_schema_refs WHERE name = 'unlimited'"
     = []);
  let unlimited_list =
    form
      [ atom "schema"; atom "unlimited-list";
        form [ atom "version"; atom "1" ];
        form
          [ atom "fields";
            form [ atom "body"; atom ":list"; atom ":any" ] ] ]
  in
  (match Store.register_schema store unlimited_list with
  | Error (Store.Unsupported_default_view _) -> ()
  | Error error ->
      failf "a :list :any default view failed with %s"
        (Store.string_of_error error)
  | Ok _ -> failf "a :list :any default view was registered");
  check "a refused :list :any registration left a schema ref"
    (Db.q db
       "SELECT name FROM midden_schema_refs WHERE name = 'unlimited-list'"
     = []);
  let card_v2 =
    form
      [ atom "schema"; atom "card"; form [ atom "version"; atom "2" ];
        form [ atom "fields"; form [ atom "title"; atom ":string" ] ] ]
  in
  (match Store.register_schema store card_v2 with
  | Error (Store.Schema_conflict { name = "card"; _ }) -> ()
  | Error error -> failf "a schema replacement failed with %s" (Store.string_of_error error)
  | Ok _ -> failf "a schema replacement was accepted without a swap");

  (* A real second process proves persistence across process death, not
     merely across a second pool in this process. Pass the exact expected
     state so the child cannot pass on a vaguer assertion. *)
  let final_head =
    match expect_ok "read final head" (Store.head store ~entity) with
    | Some head -> head
    | None -> failf "the primary entity has no final head"; exit 1
  in
  let final_stored =
    match expect_ok "read final document" (Store.get store ~entity) with
    | Some stored -> stored
    | None -> failf "the primary entity has no final document"; exit 1
  in
  let restart_env =
    [
      "MIDDEN_RESTART_CHILD=1";
      "MIDDEN_RESTART_SEQ=" ^ string_of_int final_head.seq;
      "MIDDEN_RESTART_COMMITS=" ^ string_of_int (List.length final_history);
      "MIDDEN_RESTART_AUTHOR=" ^ final_stored.author;
    ]
  in
  let environment =
    Unix.environment () |> Array.to_list
    |> List.filter (fun entry ->
           not
             (List.exists
                (fun prefix -> String.starts_with ~prefix entry)
                [ "MIDDEN_RESTART_CHILD="; "MIDDEN_RESTART_SEQ=";
                  "MIDDEN_RESTART_COMMITS="; "MIDDEN_RESTART_AUTHOR=" ]))
    |> Array.of_list
  in
  let environment = Array.append environment (Array.of_list restart_env) in
  let pid =
    Unix.create_process_env (Sys.executable_name) [| Sys.executable_name |]
      environment Unix.stdin Unix.stdout Unix.stderr
  in
  let _, status = Unix.waitpid [] pid in
  check "a restarted process could not read the committed card"
    (status = Unix.WEXITED 0);

  if !failures > 0 then begin
    Printf.printf "store-integration: %d failure(s)\n" !failures;
    exit 1
  end;
  Printf.printf "store-integration: ok\n"

let restart_child () =
  let getenv key =
    match Sys.getenv_opt key with
    | Some value -> value
    | None -> failwith ("the restart parent did not pass " ^ key)
  in
  let expected_seq = int_of_string (getenv "MIDDEN_RESTART_SEQ") in
  let expected_commits = int_of_string (getenv "MIDDEN_RESTART_COMMITS") in
  let expected_author = getenv "MIDDEN_RESTART_AUTHOR" in
  let store = Store.connect (Store.config_from_env ()) in
  (match Store.get store ~entity with
  | Ok (Some stored) ->
      check "the restarted process saw the wrong seq" (stored.seq = expected_seq);
      check "the restarted process saw the wrong author"
        (stored.author = expected_author);
      check "the restarted process saw the wrong entity spelling"
        (stored.entity = entity)
  | Ok None -> failf "the restarted process did not find the committed card"
  | Error error ->
      failf "the restarted process could not read: %s"
        (Store.string_of_error error));
  match Store.history store ~entity with
  | Ok history ->
      check "the restarted process saw the wrong commit count"
        (List.length history = expected_commits);
      (match history with
      | newest :: _ -> check "history is not newest first" (newest.seq = expected_seq)
      | [] -> failf "the restarted process saw no history")
  | Error error ->
      failf "the restarted process could not read history: %s"
        (Store.string_of_error error)

let () =
  match
    (Sys.getenv_opt "MIDDEN_TEST_PG", Sys.getenv_opt "MIDDEN_RESTART_CHILD")
  with
  | Some "1", Some "1" ->
      Eio_main.run @@ fun env ->
      Eio.Switch.run @@ fun sw ->
      Pgx_eio.with_ctx (Pgx_eio.Ctx.of_stdenv ~sw env) restart_child;
      if !failures > 0 then exit 1
      else print_endline "store-integration: restart child ok"
  | Some "1", _ ->
      Eio_main.run @@ fun env ->
      Eio.Switch.run @@ fun sw ->
      Pgx_eio.with_ctx
        (Pgx_eio.Ctx.of_stdenv ~sw env)
        (fun () -> run ~clock:(Eio.Stdenv.clock env) ())
  | _ ->
      print_endline
        "store-integration: SKIP (set MIDDEN_TEST_PG=1 and boot scripts/dev.sh start-pg)"
