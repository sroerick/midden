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

let int_of_row row index =
  Int64.to_int (Pgx.Value.to_int64_exn (List.nth row index))

let cell row index = Pgx.Value.to_string (List.nth row index)

let default_rows db =
  Db.q db
    "SELECT title, priority, author, seq FROM card ORDER BY entity"
  |> List.map (fun row ->
         (cell row 0, int_of_row row 1, cell row 2, int_of_row row 3))

let clean_database db =
  Db.q_unit db "DROP TABLE IF EXISTS card CASCADE";
  Db.q_unit db "TRUNCATE midden_commits, midden_heads, midden_schema_refs, \
                midden_values CASCADE"

let check_chain label history =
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
      previous := Some commit.chain)
    (List.rev history)

let run () =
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
  check_chain "the first commit" history;
  check "get invented an entity"
    (expect_ok "read a missing entity"
       (Store.get store ~entity:"00000000-0000-4000-8000-000000000099")
    = None);

  (* The default view is a real typed table, keeps personal fields out,
     and is updated in the write transaction. *)
  let rows =
    Db.q ~params:[ Pgx.Value.of_string entity ] db
      "SELECT title, priority, author, seq FROM card WHERE entity = $1::uuid"
  in
  (match rows with
  | [ row ] ->
      check "the default view lost the title" (cell row 0 = Some "first card");
      check "the default view lost priority" (int_of_row row 1 = 2);
      check "the default view lost the author" (cell row 2 = Some "alice");
      check "the default view lost the seq" (int_of_row row 3 = 1)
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
         ~author:"alice" ~reason:"card.2" (document ~title:"second card" ()))
  in
  check "the second commit is not seq 2" (second.seq = 2);
  (match expect_ok "read the updated card" (Store.get store ~entity) with
  | Some stored -> check "get did not return the update" (stored.document = document ~title:"second card" ())
  | None -> failf "the updated card disappeared");
  (match Store.put store ~entity ~prev:(Some first.head) ~schema:schema.hash
           ~author:"mallory" (document ~title:"stale write" ()) with
  | Error (Store.Conflict (Some head)) when head = second.head -> ()
  | Error error -> failf "a stale write failed with %s" (Store.string_of_error error)
  | Ok _ -> failf "a stale write was accepted");
  check "a conflict changed history"
    (List.length (expect_ok "history after conflict" (Store.history store ~entity)) = 2);

  (* The default view is a derived table: deleting its rows and folding
     live heads back through the projection reproduces it exactly. *)
  let view_before = default_rows db in
  Db.q_unit db "DELETE FROM card";
  check "the default-view delete did not take effect" (default_rows db = []);
  expect_ok "rebuild the default view"
    (Store.rebuild_default_view store ~schema:schema.hash);
  check "rebuilding the default view did not reproduce it"
    (default_rows db = view_before);

  (* A bad document is refused before any commit. *)
  (match Store.put store ~entity ~prev:(Some second.head) ~schema:schema.hash
           ~author:"alice" (document ~priority:"not-an-int" ()) with
  | Error (Store.Invalid_document (Schema.Bad_document _)) -> ()
  | Error error -> failf "an invalid document failed with %s" (Store.string_of_error error)
  | Ok _ -> failf "an invalid document was accepted");

  (* A failure during default-view maintenance must roll the commit back. *)
  (match Store.put store ~entity ~prev:(Some second.head) ~schema:schema.hash
           ~author:"alice" (document ~lane:"not-a-uuid" ()) with
  | Error (Store.Postgres _) -> ()
  | Error error -> failf "the bad default-view write failed with %s" (Store.string_of_error error)
  | Ok _ -> failf "a failing default-view write committed");
  check "the failed projection write was not rolled back"
    (List.length (expect_ok "history after rollback" (Store.history store ~entity)) = 2);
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
  check_chain "the final log" final_history;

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
     merely across a second pool in this process. *)
  let environment =
    Unix.environment () |> Array.to_list
    |> List.filter (fun entry ->
           not (String.starts_with ~prefix:"MIDDEN_RESTART_CHILD=" entry))
    |> Array.of_list
  in
  let environment = Array.append environment [| "MIDDEN_RESTART_CHILD=1" |] in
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
  let store = Store.connect (Store.config_from_env ()) in
  (match Store.get store ~entity with
  | Ok (Some stored) when stored.seq >= 2 -> ()
  | Ok _ -> failf "the restarted process did not find the committed card"
  | Error error ->
      failf "the restarted process could not read: %s"
        (Store.string_of_error error));
  match Store.history store ~entity with
  | Ok history when List.length history >= 2 -> ()
  | Ok history ->
      failf "the restarted process saw %d commits" (List.length history)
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
        run
  | _ ->
      print_endline
        "store-integration: SKIP (set MIDDEN_TEST_PG=1 and boot scripts/dev.sh start-pg)"
