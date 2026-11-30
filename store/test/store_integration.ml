(* Integration tests for the durable M1 write path. These require a live
   Postgres. With MIDDEN_TEST_PG unset the suite prints SKIP and exits 0
   so pure unit tests never need a database; with MIDDEN_TEST_PG set to
   anything but "1" the gate is misconfigured and the suite fails rather
   than reporting a vacuous green. scripts/dev.sh start-pg boots the
   isolated midden cluster on :5438. *)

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
let entity_tx_a = "00000000-0000-4000-8000-000000000003"
let entity_tx_b = "00000000-0000-4000-8000-000000000004"
let entity_tx_c = "00000000-0000-4000-8000-000000000005"
let entity_tx_d = "00000000-0000-4000-8000-000000000006"
let entity_tx_e = "00000000-0000-4000-8000-000000000007"
let entity_tx_f = "00000000-0000-4000-8000-000000000008"
let entity_tx_g = "00000000-0000-4000-8000-000000000009"
let entity_tx_h = "00000000-0000-4000-8000-00000000000a"
let entity_collide = "00000000-0000-4000-8000-00000000000b"
let entity_collide_other = "00000000-0000-4000-8000-00000000000c"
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

(* card v2 renames title to name and adds done with a :bool default. The
   :personal field stays in the schema but is still not projected. *)
let card_v2_form =
  form
    [ atom "schema"; atom "card"; form [ atom "version"; atom "2" ];
      form
        [ atom "from"; atom "1";
          form [ atom "rename"; atom "title"; atom "name" ];
          form [ atom "add"; atom "done"; atom ":bool"; atom "false" ] ];
      form
        [ atom "fields";
          form [ atom "done"; atom ":bool" ];
          form [ atom "lane"; atom ":ref"; atom "lane" ];
          form [ atom "name"; atom ":string" ];
          form [ atom "owner-email"; atom ":string"; atom ":personal" ];
          form [ atom "priority"; atom ":int" ] ] ]

let card_v2_document ?(name = "v2 card") ?(finished = "true")
    ?(priority = "2") ?(lane = lane) () =
  (* Byte-sorted keys: done, lane, name, owner-email, priority. *)
  form
    [ form [ atom "done"; atom finished ];
      form [ atom "lane"; atom lane ];
      form [ atom "name"; atom name ];
      form [ atom "owner-email"; atom "owner@example.invalid" ];
      form [ atom "priority"; atom priority ] ]

(* card v3 proves the chain walker: a v1 document must pass through v2 to
   reach v3. *)
let card_v3_form =
  form
    [ atom "schema"; atom "card"; form [ atom "version"; atom "3" ];
      form
        [ atom "from"; atom "2";
          form [ atom "rename"; atom "name"; atom "label" ];
          form [ atom "add"; atom "score"; atom ":int"; atom "0" ] ];
      form
        [ atom "fields";
          form [ atom "done"; atom ":bool" ];
          form [ atom "label"; atom ":string" ];
          form [ atom "lane"; atom ":ref"; atom "lane" ];
          form [ atom "owner-email"; atom ":string"; atom ":personal" ];
          form [ atom "priority"; atom ":int" ];
          form [ atom "score"; atom ":int" ] ] ]

let tx_write ?(prev = None) ?reason ~entity ~schema document : Store.write =
  { entity; prev; schema; reason; document }

let document_atom document name =
  match document with
  | Csexp.List entries ->
      List.find_map
        (function
          | Csexp.List [ Csexp.Atom key; Csexp.Atom value ] when key = name ->
              Some value
          | _ -> None)
        entries
  | Csexp.Atom _ -> None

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

let table_columns db table =
  Db.q
    ~params:[ Pgx.Value.of_string table ]
    db
    "SELECT column_name FROM information_schema.columns WHERE table_name = $1 \
     ORDER BY ordinal_position"
  |> List.map (fun row -> text_of_row row 0)

let internal_tables db kind =
  Db.q
    ~params:[ Pgx.Value.of_string ("midden_internal_" ^ kind ^ "_%") ]
    db
    "SELECT tablename FROM pg_tables WHERE schemaname = 'public' AND \
     tablename LIKE $1 ORDER BY tablename"
  |> List.map (fun row -> text_of_row row 0)

let drop_internal_tables db =
  List.iter
    (fun table ->
      Db.q_unit db (Printf.sprintf "DROP TABLE IF EXISTS %s CASCADE" table))
    (internal_tables db "build" @ internal_tables db "previous")

let card_v2_rows db =
  Db.q db
    "SELECT entity::text, \"name\", done, priority, author, seq, \
     to_char(at AT TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS\"Z\"') FROM \
     card ORDER BY entity"
  |> List.map (fun row ->
         ( text_of_row row 0, cell row 1,
           Pgx.Value.to_bool_exn (List.nth row 2), int_of_row row 3,
           cell row 4, int_of_row row 5, cell row 6 ))

let card_v3_rows db =
  Db.q db
    "SELECT entity::text, label, done, priority, score, author, seq, \
     to_char(at AT TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS\"Z\"') FROM \
     card ORDER BY entity"
  |> List.map (fun row ->
         ( text_of_row row 0, cell row 1,
           Pgx.Value.to_bool_exn (List.nth row 2), int_of_row row 3,
           int_of_row row 4, cell row 5, int_of_row row 6, cell row 7 ))

let card_v2_row db entity =
  Db.q
    ~params:[ Pgx.Value.of_string entity ]
    db
    "SELECT \"name\", done, priority, author, seq FROM card WHERE entity = \
     $1::uuid"
  |> function
  | [ row ] ->
      Some
        ( cell row 0,
          Pgx.Value.to_bool_exn (List.nth row 1),
          int_of_row row 2,
          cell row 3,
          int_of_row row 4 )
  | [] -> None
  | _ -> failwith "card_v2_row"

let card_v3_row db entity =
  Db.q
    ~params:[ Pgx.Value.of_string entity ]
    db
    "SELECT label, done, priority, score, author FROM card WHERE entity = \
     $1::uuid"
  |> function
  | [ row ] ->
      Some
        ( cell row 0,
          Pgx.Value.to_bool_exn (List.nth row 1),
          int_of_row row 2,
          int_of_row row 3,
          cell row 4 )
  | [] -> None
  | _ -> failwith "card_v3_row"

let schema_ref_version db name =
  match
    Db.q
      ~params:[ Pgx.Value.of_string name ]
      db
      "SELECT version FROM midden_schema_refs WHERE name = $1"
  with
  | [ row ] -> Some (int_of_row row 0)
  | [] -> None
  | _ -> failwith "schema_ref_version"

let clean_database db =
  drop_internal_tables db;
  Db.q_unit db
    "DROP TABLE IF EXISTS card, kitchen, note, collide_src, \
     collide_src__midden_previous, \"card__midden_build\", \
     \"card__midden_previous\", \"kitchen__midden_build\", \
     \"kitchen__midden_previous\", \"note__midden_build\", \
     \"note__midden_previous\", card_open, card_counts, card_sum CASCADE";
  Db.q_unit db
    "TRUNCATE midden_commits, midden_heads, midden_schema_refs, \
     midden_schema_versions, midden_projections, midden_cursors, \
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
     WHERE c.namespace = 'local' ORDER BY c.seq"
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

  (* The bootstrap creates exactly the relations the book names, and the
     migration markers that record the storage generation. The book's
     durable write path is a statement about these tables, so their
     presence is checked before any write. *)
  let book_tables =
    Db.q db
      "SELECT tablename FROM pg_tables WHERE schemaname = 'public' AND \
       tablename IN ('midden_values', 'midden_commits', 'midden_heads', \
       'midden_schema_refs', 'midden_schema_migrations') ORDER BY tablename"
    |> List.map (fun row -> text_of_row row 0)
  in
  check "the bootstrap is missing a book relation"
    (book_tables =
     [ "midden_commits"; "midden_heads"; "midden_schema_migrations";
       "midden_schema_refs"; "midden_values" ]);
  let migrations =
    Db.q db "SELECT name FROM midden_schema_migrations ORDER BY name"
    |> List.map (fun row -> text_of_row row 0)
  in
  check "the bootstrap did not record the migration markers"
    (migrations = [ "0001-init"; "0002-phase2" ]);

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
  | Error (Store.Conflict { entity = e; head = Some head })
    when e = entity && head = second.head ->
      ()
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
  (* The default view is a derived index, so a rebuild recreates a view
     table that was dropped outright instead of failing to replay into it. *)
  Db.q_unit db "DROP TABLE kitchen";
  expect_ok "rebuild a dropped kitchen view"
    (Store.rebuild_default_view store ~schema:kitchen.hash);
  check "rebuilding a dropped view did not recreate it"
    (kitchen_rows db = kitchen_before);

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

  (* F2: schema_refs is derived too, so it can be dropped and rebuilt from
     the stored versions alone. *)
  let card_ref_before = schema_ref_version db "card" in
  Db.q_unit db "DELETE FROM midden_schema_refs";
  check "the schema_refs delete did not take effect"
    (schema_ref_version db "card" = None);
  expect_ok "rebuild schema refs" (Store.rebuild_schema_refs store);
  check "rebuilding schema_refs did not reproduce the index"
    (schema_ref_version db "card" = card_ref_before);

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

  (* A tx is all or nothing: two creates land with consecutive seqs, share
     one tx UUID and one timestamp, and become visible together. *)
  let group =
    expect_ok "write a two-entity transaction"
      (Store.tx store ~author:"tx-author" ~actor:"tx-agent"
         [
           tx_write ~entity:entity_tx_a ~schema:schema.hash ~reason:"tx.a"
             (document ~title:"tx a" ());
           tx_write ~entity:entity_tx_b ~schema:schema.hash ~reason:"tx.b"
             (document ~title:"tx b" ());
         ])
  in
  (match group with
  | [ a; b ] ->
      check "the tx did not assign consecutive seqs" (b.seq = a.seq + 1);
      check "the tx receipts do not share a tx" (a.tx = b.tx);
      check "the tx receipts do not share a timestamp" (a.at = b.at)
  | receipts -> failf "the tx returned %d receipts" (List.length receipts));
  (match
     expect_ok "history of tx a" (Store.history store ~entity:entity_tx_a)
   with
  | [ commit ] ->
      check "the tx commit lost the actor" (commit.actor = Some "tx-agent");
      check "the tx commit lost the reason" (commit.reason = Some "tx.a")
  | commits -> failf "tx a has %d commits" (List.length commits));
  (match
     expect_ok "history of tx b" (Store.history store ~entity:entity_tx_b)
   with
  | [ commit ] -> check "tx b lost its reason" (commit.reason = Some "tx.b")
  | commits -> failf "tx b has %d commits" (List.length commits));
  (match expect_ok "read tx b" (Store.get store ~entity:entity_tx_b) with
  | Some stored ->
      check "tx b did not land" (stored.document = document ~title:"tx b" ())
  | None -> failf "tx b is missing");
  check_global_log "after the two-entity tx" db;

  (* tx is restart-safe like put: a second pool, standing in for another
     process, resolves both receipts of the group to one stored tx UUID
     and one timestamp out of the log alone. *)
  (match
     ( expect_ok "restarted history of tx a"
         (Store.history restarted ~entity:entity_tx_a),
       expect_ok "restarted history of tx b"
         (Store.history restarted ~entity:entity_tx_b) )
   with
  | [ a_commit ], [ b_commit ] ->
      check "a restarted pool lost the tx UUID" (a_commit.tx = b_commit.tx);
      check "a restarted pool lost the tx timestamp" (a_commit.at = b_commit.at)
  | a_commits, b_commits ->
      failf "a restarted pool saw %d and %d tx commits"
        (List.length a_commits) (List.length b_commits));

  let head_a =
    match expect_ok "read tx a head" (Store.head store ~entity:entity_tx_a) with
    | Some head -> head.head
    | None -> failf "tx a has no head"; None
  in
  let before_tx_refusals = store_counts db in

  (* One stale prev refuses the whole group, including the write that
     would otherwise have landed. *)
  (match
     Store.tx store ~author:"tx-author"
       [
         tx_write ~entity:entity_tx_a ~prev:None ~schema:schema.hash
           (document ~title:"stale in a group" ());
         tx_write ~entity:entity_tx_c ~schema:schema.hash
           (document ~title:"would have landed" ());
       ]
   with
  | Error (Store.Conflict { entity = e; head })
    when e = entity_tx_a && head = head_a ->
      ()
  | Error error ->
      failf "a conflicting tx failed with %s" (Store.string_of_error error)
  | Ok _ -> failf "a conflicting tx was accepted");
  check "a conflicting tx changed the stored counts"
    (store_counts db = before_tx_refusals);
  check "a conflicting tx wrote its other entity"
    (expect_ok "read tx c" (Store.get store ~entity:entity_tx_c) = None);

  (* A conflict on a later write must refuse the earlier write too. *)
  let stored_a_before_late_conflict =
    expect_ok "tx a before the later conflict"
      (Store.get store ~entity:entity_tx_a)
  in
  (match
     Store.tx store ~author:"tx-author"
       [
         tx_write ~entity:entity_tx_a ~prev:head_a ~schema:schema.hash
           (document ~title:"would have updated" ());
         tx_write ~entity:entity_tx_b ~prev:None ~schema:schema.hash
           (document ~title:"stale b" ());
       ]
   with
  | Error (Store.Conflict { entity = e; _ }) when e = entity_tx_b -> ()
  | Error error ->
      failf "a later conflict failed with %s" (Store.string_of_error error)
  | Ok _ -> failf "a later conflict was accepted");
  check "a later conflict changed the stored counts"
    (store_counts db = before_tx_refusals);
  check "a later conflict applied the earlier write"
    (expect_ok "tx a after the later conflict"
       (Store.get store ~entity:entity_tx_a)
    = stored_a_before_late_conflict);

  (* One invalid document refuses the group, even when the first write is
     valid. *)
  (match
     Store.tx store ~author:"tx-author"
       [
         tx_write ~entity:entity_tx_d ~schema:schema.hash
           (document ~title:"valid first" ());
         tx_write ~entity:entity_tx_a ~prev:head_a ~schema:schema.hash
           (document ~priority:"not-an-int" ());
       ]
   with
  | Error (Store.Invalid_document (Schema.Bad_document _)) -> ()
  | Error error ->
      failf "an invalid tx failed with %s" (Store.string_of_error error)
  | Ok _ -> failf "an invalid tx was accepted");
  check "an invalid tx changed the stored counts"
    (store_counts db = before_tx_refusals);
  check "an invalid tx wrote its valid first write"
    (expect_ok "read tx d" (Store.get store ~entity:entity_tx_d) = None);

  (* A projection failure on a later write rolls back the earlier insert,
     not only the validation that happened before any row was written. *)
  (match
     Store.tx store ~author:"tx-author"
       [
         tx_write ~entity:entity_tx_f ~schema:schema.hash
           (document ~title:"valid but rolled back" ());
         tx_write ~entity:entity_tx_g ~schema:schema.hash
           (document ~lane:"not-a-uuid" ());
       ]
   with
  | Error (Store.Postgres _) -> ()
  | Error error ->
      failf "a projection-failing tx failed with %s"
        (Store.string_of_error error)
  | Ok _ -> failf "a projection-failing tx was accepted");
  check "a projection-failing tx changed the stored counts"
    (store_counts db = before_tx_refusals);
  check "a projection-failing tx wrote its valid first write"
    (expect_ok "read tx f after rollback"
       (Store.get store ~entity:entity_tx_f)
    = None);
  check "a projection-failing tx wrote its failing second write"
    (expect_ok "read tx g after rollback"
       (Store.get store ~entity:entity_tx_g)
    = None);

  (* put is tx with a single write: the same rollback covers it, so a
     default-view failure leaves no value, no commit, no head, and no seq. *)
  let entity_view_fail = "00000000-0000-4000-8000-00000000000d" in
  let before_view_fail = store_counts db in
  (match
     Store.put store ~entity:entity_view_fail ~prev:None ~schema:schema.hash
       ~author:"tx-author" (document ~lane:"not-a-uuid" ())
   with
  | Error (Store.Postgres _) -> ()
  | Error error ->
      failf "a projection-failing put failed with %s"
        (Store.string_of_error error)
  | Ok _ -> failf "a projection-failing put was accepted");
  check "a projection-failing put changed the stored counts"
    (store_counts db = before_view_fail);
  check "a projection-failing put wrote a value, commit, or head"
    (expect_ok "read the view-failing entity"
       (Store.get store ~entity:entity_view_fail)
    = None
    && expect_ok "read the view-failing head"
         (Store.head store ~entity:entity_view_fail)
       = None);

  (* A cross-schema update refuses the group too. *)
  (match
     Store.tx store ~author:"tx-author"
       [
         tx_write ~entity:entity_tx_f ~schema:schema.hash (document ());
         tx_write ~entity:entity_tx_a ~prev:head_a ~schema:kitchen.hash
           kitchen_document;
       ]
   with
  | Error (Store.Schema_change { entity = e; _ }) when e = entity_tx_a -> ()
  | Error error ->
      failf "a cross-schema tx failed with %s" (Store.string_of_error error)
  | Ok _ -> failf "a cross-schema tx was accepted");
  check "a cross-schema tx changed the stored counts"
    (store_counts db = before_tx_refusals);
  check "a cross-schema tx wrote its first entity"
    (expect_ok "read tx f" (Store.get store ~entity:entity_tx_f) = None);

  (* One entity may appear once per group. *)
  (match
     Store.tx store ~author:"tx-author"
       [
         tx_write ~entity:entity_tx_e ~schema:schema.hash (document ());
         tx_write ~entity:entity_tx_e ~schema:schema.hash
           (document ~title:"again" ());
       ]
   with
  | Error (Store.Duplicate_write e) when e = entity_tx_e -> ()
  | Error error ->
      failf "a duplicate-entity tx failed with %s" (Store.string_of_error error)
  | Ok _ -> failf "a duplicate-entity tx was accepted");
  check "a duplicate-entity tx changed the stored counts"
    (store_counts db = before_tx_refusals);

  (match Store.tx store ~author:"tx-author" [] with
  | Ok [] -> ()
  | Ok _ -> failf "an empty tx returned receipts"
  | Error error -> failf "an empty tx failed with %s" (Store.string_of_error error));
  (match Store.tx store ~author:"" [] with
  | Ok [] -> ()
  | Ok _ -> failf "an empty tx with an empty author returned receipts"
  | Error error ->
      failf "an empty tx with an empty author failed with %s"
        (Store.string_of_error error));
  check "an empty tx changed the stored counts"
    (store_counts db = before_tx_refusals);

  (* A group may span schemas; both commits still share one tx. *)
  let mixed =
    expect_ok "write a cross-schema transaction"
      (Store.tx store ~author:"tx-author"
         [
           tx_write ~entity:entity_tx_g ~schema:schema.hash
             (document ~title:"mixed card" ());
           tx_write ~entity:entity_tx_h ~schema:kitchen.hash kitchen_document;
         ])
  in
  (match mixed with
  | [ g; h ] ->
      check "the mixed tx did not assign consecutive seqs" (h.seq = g.seq + 1);
      check "the mixed tx did not share a tx" (g.tx = h.tx)
  | receipts -> failf "the mixed tx returned %d receipts" (List.length receipts));
  check_global_log "after the mixed tx" db;

  (* Declared M1 limits fail closed: a jsonb mapping with no defined
     document representation. *)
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
  (* Schema v2 rebuilds the default view beside the old one and swaps it.
     No commit is rewritten; the v1 documents are lensed on replay. *)
  let commits_before_v2 = count_commits db in
  let max_before_v2 = max_seq db in
  let history_before_v2 =
    expect_ok "card history before v2" (Store.history store ~entity)
  in
  let stored_before_v2 =
    match expect_ok "card before v2" (Store.get store ~entity) with
    | Some stored -> stored
    | None -> failf "the card disappeared before v2"; exit 1
  in
  check "the v1 card is not under the v1 schema"
    (stored_before_v2.schema = schema.hash);
  let card_v2 =
    expect_ok "register card v2" (Store.register_schema store card_v2_form)
  in
  check "card v2 got the wrong version" (card_v2.version = 2);
  check "card v2 did not get a new hash" (card_v2.hash <> schema.hash);
  check "registering v2 wrote a commit"
    (count_commits db = commits_before_v2 && max_seq db = max_before_v2);
  check "registering v2 rewrote history"
    (expect_ok "card history after v2" (Store.history store ~entity)
    = history_before_v2);
  check_global_log "after the v2 swap" db;
  check "the v2 default view has the wrong columns"
    (table_columns db "card"
    = [ "done"; "lane"; "name"; "priority"; "entity"; "seq"; "author"; "at" ]);
  (match internal_tables db "previous" with
  | [ table ] ->
      check "the v1 table was not kept as the previous table"
        (List.mem "title" (table_columns db table))
  | tables ->
      failf "expected one internal previous table, found %d"
        (List.length tables));
  check "a build table leaked after v2" (internal_tables db "build" = []);
  check "the v2 view kept a personal field"
    (not (List.mem "owner-email" (table_columns db "card")));
  (match card_v2_row db entity with
  | Some (name, done_, priority, author, seq) ->
      check "the v2 view lost the renamed title"
        (name = document_atom stored_before_v2.document "title");
      check "the v2 view did not add the default" (done_ = false);
      check "the v2 view lost priority" (priority = 2);
      check "the v2 view lost the author" (author = Some stored_before_v2.author);
      check "the v2 view lost the seq" (seq = stored_before_v2.seq)
  | None -> failf "the v2 view lost the primary card");
  (match card_v2_row db entity_upper with
  | Some (name, done_, _, _, _) ->
      check "the v2 view lost the uppercase card" (name = Some "upper");
      check "the v2 view did not default the uppercase card" (done_ = false)
  | None -> failf "the v2 view lost the uppercase card");
  (match card_v2_row db entity_tx_a with
  | Some (name, _, _, _, _) -> check "the v2 view lost tx a" (name = Some "tx a")
  | None -> failf "the v2 view lost tx a");

  (* The stored document still cites v1; a versioned read lenses it. *)
  (match expect_ok "read the stored v1 card" (Store.get store ~entity) with
  | Some stored ->
      check "get did not keep the stored v1 shape"
        (stored.schema = schema.hash
        && document_atom stored.document "title" <> None)
  | None -> failf "the v1 card disappeared");
  (match
     expect_ok "read the card as v2"
       (Store.get_as store ~entity ~version:2)
   with
  | Some stored ->
      check "get_as did not set the v2 schema" (stored.schema = card_v2.hash);
      check "get_as did not rename the field"
        (document_atom stored.document "name"
        = document_atom stored_before_v2.document "title");
      check "get_as did not add the default"
        (document_atom stored.document "done" = Some "false")
  | None -> failf "the v2 read disappeared");

  (* An existing v1 entity may move forward to v2; moving back is refused. *)
  let head_before_v2 =
    match
      expect_ok "read the card head before the v2 write"
        (Store.head store ~entity)
    with
    | Some head -> head.head
    | None -> failf "the card has no head before the v2 write"; None
  in
  let v2_receipt =
    expect_ok "update the card under v2"
      (Store.put store ~entity ~prev:head_before_v2 ~schema:card_v2.hash
         ~author:"carol" ~reason:"card.v2"
         (card_v2_document ~name:"v2 card" ~finished:"true" ()))
  in
  check "the v2 update got the wrong seq" (v2_receipt.seq = max_before_v2 + 1);
  (match card_v2_row db entity with
  | Some (name, done_, priority, author, _) ->
      check "the v2 update did not reach the view" (name = Some "v2 card");
      check "the v2 update did not set done" done_;
      check "the v2 update lost priority" (priority = 2);
      check "the v2 update lost the author" (author = Some "carol")
  | None -> failf "the v2 update removed the card");
  let after_v2_write = store_counts db in
  (match
     Store.put store ~entity ~prev:(Some v2_receipt.head) ~schema:schema.hash
       ~author:"carol" (document ())
   with
  | Error (Store.Schema_change { entity = e; _ }) when e = entity -> ()
  | Error error ->
      failf "a v1 downgrade failed with %s" (Store.string_of_error error)
  | Ok _ -> failf "a v1 downgrade was accepted");
  check "a v1 downgrade changed the stored counts"
    (store_counts db = after_v2_write);
  (match Store.get_as store ~entity ~version:1 with
  | Error (Store.Invalid_lens (Schema.Lens_source _)) -> ()
  | Error error ->
      failf "a backward read failed with %s" (Store.string_of_error error)
  | Ok _ -> failf "a backward read was accepted");
  (match Store.get_as store ~entity ~version:99 with
  | Error (Store.Unknown_schema_version { name = "card"; version = 99 }) -> ()
  | Error error ->
      failf "an unknown version read failed with %s"
        (Store.string_of_error error)
  | Ok _ -> failf "an unknown version read was accepted");

  (* A v1 write against an entity whose view is v2 is lensed forward at
     write time. *)
  let upper_head =
    match expect_ok "read the upper head" (Store.head store ~entity:entity_upper) with
    | Some head -> head.head
    | None -> failf "the upper card has no head"; None
  in
  ignore
    (expect_ok "update the upper card under v1"
       (Store.put store ~entity:entity_upper ~prev:upper_head ~schema:schema.hash
          ~author:"dave" (document ~title:"upper v1 update" ())));
  (match card_v2_row db entity_upper with
  | Some (name, done_, _, author, _) ->
      check "the v2 view did not lens the v1 update"
        (name = Some "upper v1 update");
      check "the v2 view did not default the v1 update" (done_ = false);
      check "the v2 view lost the v1 update's author" (author = Some "dave")
  | None -> failf "the v1 update removed the upper card");
  check_global_log "after the v2 writes" db;

  (* The given hash names the schema; the rebuild always targets the
     registered latest version. *)
  let v2_rows_before = card_v2_rows db in
  Db.q_unit db "DELETE FROM card";
  check "the card delete did not take effect" (card_v2_rows db = []);
  expect_ok "rebuild the v2 view from a v1 hash"
    (Store.rebuild_default_view store ~schema:schema.hash);
  check "rebuilding the v2 view did not reproduce it"
    (card_v2_rows db = v2_rows_before);

  (* v3 walks the chain: a v1 document passes through v2 to reach v3. *)
  let card_v3 =
    expect_ok "register card v3" (Store.register_schema store card_v3_form)
  in
  check "card v3 got the wrong version" (card_v3.version = 3);
  check "the v3 default view has the wrong columns"
    (table_columns db "card"
    = [ "done"; "label"; "lane"; "priority"; "score"; "entity"; "seq"; "author";
        "at" ]);
  (match internal_tables db "previous" with
  | [ table ] ->
      check "the v2 table was not kept as the previous table"
        (List.mem "name" (table_columns db table)
        && not (List.mem "title" (table_columns db table)))
  | tables ->
      failf "expected one internal previous table, found %d"
        (List.length tables));
  check "a build table leaked after v3" (internal_tables db "build" = []);
  (match card_v3_row db entity with
  | Some (label, done_, priority, score, author) ->
      check "the v3 view did not walk v2 -> v3" (label = Some "v2 card");
      check "the v3 view lost done" done_;
      check "the v3 view lost priority" (priority = 2);
      check "the v3 view did not add score" (score = 0);
      check "the v3 view lost the v2 author" (author = Some "carol")
  | None -> failf "the v3 view lost the v2 card");
  (match card_v3_row db entity_upper with
  | Some (label, _, _, score, _) ->
      check "the v3 view did not walk v1 -> v2 -> v3"
        (label = Some "upper v1 update");
      check "the v3 view did not add score to the v1 row" (score = 0)
  | None -> failf "the v3 view lost the v1 card");
  (match
     expect_ok "read the v1 card as v3"
       (Store.get_as store ~entity:entity_upper ~version:3)
   with
  | Some stored ->
      check "get_as v3 did not set the schema" (stored.schema = card_v3.hash);
      check "get_as v3 did not rename across the chain"
        (document_atom stored.document "label" = Some "upper v1 update");
      check "get_as v3 did not add score"
        (document_atom stored.document "score" = Some "0")
  | None -> failf "the v3 read disappeared");
  check_global_log "after the v3 swap" db;

  (* A v1 write while the view is v3 walks the whole chain at write time,
     and the v3 view itself can be rebuilt. *)
  let upper_head_v3 =
    match
      expect_ok "read the upper head under v3" (Store.head store ~entity:entity_upper)
    with
    | Some head -> head.head
    | None -> failf "the upper card has no head under v3"; None
  in
  ignore
    (expect_ok "update the upper card under v1 with a v3 view"
       (Store.put store ~entity:entity_upper ~prev:upper_head_v3
          ~schema:schema.hash ~author:"erin"
          (document ~title:"upper v1 under v3" ())));
  (match card_v3_row db entity_upper with
  | Some (label, _, _, score, author) ->
      check "the v3 view did not lens the v1 write"
        (label = Some "upper v1 under v3");
      check "the v3 view lost the v1 write's author" (author = Some "erin");
      check "the v3 view did not add score to the v1 write" (score = 0)
  | None -> failf "the v1 write removed the upper card under v3");
  let v3_rows_rebuild = card_v3_rows db in
  Db.q_unit db "DELETE FROM card";
  expect_ok "rebuild the v3 view"
    (Store.rebuild_default_view store ~schema:card_v3.hash);
  check "rebuilding the v3 view did not reproduce it"
    (card_v3_rows db = v3_rows_rebuild);
  check_global_log "after the v3 rebuild" db;

  (* A second name with no rows proves the registration check is
     document-free: the bad lens below must be refused without a replay
     to catch it. *)
  let note_v1 =
    form
      [ atom "schema"; atom "note"; form [ atom "version"; atom "1" ];
        form [ atom "fields"; form [ atom "title"; atom ":string" ] ] ]
  in
  ignore (expect_ok "register note v1" (Store.register_schema store note_v1));
  let note_columns_before = table_columns db "note" in
  let previous_before_note = internal_tables db "previous" in

  (* Refused evolutions leave the registered version, the value count,
     and the live table exactly where they were. *)
  let after_v3 = store_counts db in
  let v3_rows_before = card_v3_rows db in
  let expect_evolution_refused label expected result =
    (match (expected, result) with
    | "conflict", Error (Store.Schema_conflict { name = "card"; _ }) -> ()
    | "lens", Error (Store.Invalid_lens _) -> ()
    | _, Error error ->
        failf "%s failed with %s" label (Store.string_of_error error)
    | _, Ok _ -> failf "%s was accepted" label);
    check (label ^ " changed the stored counts") (store_counts db = after_v3);
    check (label ^ " moved the card ref") (schema_ref_version db "card" = Some 3);
    check (label ^ " changed the v3 table")
      (table_columns db "card"
      = [ "done"; "label"; "lane"; "priority"; "score"; "entity"; "seq";
          "author"; "at" ]
      && card_v3_rows db = v3_rows_before)
  in
  let card_v3_alt =
    form
      [ atom "schema"; atom "card"; form [ atom "version"; atom "3" ];
        form [ atom "fields"; form [ atom "label"; atom ":string" ] ] ]
  in
  expect_evolution_refused "an in-place v3 change" "conflict"
    (Store.register_schema store card_v3_alt);
  let card_v4_no_from =
    form
      [ atom "schema"; atom "card"; form [ atom "version"; atom "4" ];
        form
          [ atom "fields";
            form [ atom "done"; atom ":bool" ];
            form [ atom "label"; atom ":string" ];
            form [ atom "lane"; atom ":ref"; atom "lane" ];
            form [ atom "owner-email"; atom ":string"; atom ":personal" ];
            form [ atom "priority"; atom ":int" ];
            form [ atom "score"; atom ":int" ] ] ]
  in
  expect_evolution_refused "a replacement with no from clause" "lens"
    (Store.register_schema store card_v4_no_from);
  let card_v4_wrong_from =
    form
      [ atom "schema"; atom "card"; form [ atom "version"; atom "4" ];
        form [ atom "from"; atom "1"; form [ atom "drop"; atom "score" ] ];
        form
          [ atom "fields";
            form [ atom "done"; atom ":bool" ];
            form [ atom "label"; atom ":string" ];
            form [ atom "lane"; atom ":ref"; atom "lane" ];
            form [ atom "owner-email"; atom ":string"; atom ":personal" ];
            form [ atom "priority"; atom ":int" ] ] ]
  in
  expect_evolution_refused
    "a from clause that skips the registered version" "lens"
    (Store.register_schema store card_v4_wrong_from);
  let card_v4_bad_step =
    form
      [ atom "schema"; atom "card"; form [ atom "version"; atom "4" ];
        form [ atom "from"; atom "3"; form [ atom "drop"; atom "missing" ] ];
        form
          [ atom "fields";
            form [ atom "done"; atom ":bool" ];
            form [ atom "label"; atom ":string" ];
            form [ atom "lane"; atom ":ref"; atom "lane" ];
            form [ atom "owner-email"; atom ":string"; atom ":personal" ];
            form [ atom "priority"; atom ":int" ];
            form [ atom "score"; atom ":int" ] ] ]
  in
  expect_evolution_refused "a lens step that does not apply" "lens"
    (Store.register_schema store card_v4_bad_step);
  let note_v2_bad =
    form
      [ atom "schema"; atom "note"; form [ atom "version"; atom "2" ];
        form [ atom "from"; atom "1"; form [ atom "drop"; atom "missing" ] ];
        form [ atom "fields"; form [ atom "title"; atom ":string" ] ] ]
  in
  (match Store.register_schema store note_v2_bad with
  | Error (Store.Invalid_lens (Schema.Step_failed _)) -> ()
  | Error error ->
      failf "an empty schema's bad lens failed with %s"
        (Store.string_of_error error)
  | Ok _ -> failf "an empty schema's bad lens was accepted");
  check "an empty schema's bad lens moved the note ref"
    (schema_ref_version db "note" = Some 1);
  check "an empty schema's bad lens changed the stored counts"
    (store_counts db = after_v3);
  check "an empty schema's bad lens changed the note table"
    (table_columns db "note" = note_columns_before);
  check "an empty schema's bad lens created a previous table"
    (internal_tables db "previous" = previous_before_note);
  let orphan =
    form
      [ atom "schema"; atom "orphan"; form [ atom "version"; atom "2" ];
        form
          [ atom "from"; atom "1"; form [ atom "rename"; atom "a"; atom "b" ] ];
        form [ atom "fields"; form [ atom "b"; atom ":string" ] ] ]
  in
  (match Store.register_schema store orphan with
  | Error (Store.Invalid_lens _) -> ()
  | Error error ->
      failf "an orphan from clause failed with %s" (Store.string_of_error error)
  | Ok _ -> failf "an orphan from clause was accepted");
  check "an orphan from clause left a schema ref"
    (schema_ref_version db "orphan" = None);
  check "card still reports v3" (schema_ref_version db "card" = Some 3);

  (* Derived tables live under a reserved, hash-derived name, so a schema
     whose name happens to end in the old suffix is not overwritten. *)
  let collide_v1 =
    form
      [ atom "schema"; atom "collide_src"; form [ atom "version"; atom "1" ];
        form [ atom "fields"; form [ atom "title"; atom ":string" ] ] ]
  in
  let collide_other_v1 =
    form
      [ atom "schema"; atom "collide_src__midden_previous";
        form [ atom "version"; atom "1" ];
        form [ atom "fields"; form [ atom "body"; atom ":string" ] ] ]
  in
  let collide =
    expect_ok "register the collision source"
      (Store.register_schema store collide_v1)
  in
  let collide_other =
    expect_ok "register the collision neighbour"
      (Store.register_schema store collide_other_v1)
  in
  ignore
    (expect_ok "write the collision source"
       (Store.put store ~entity:entity_collide ~prev:None ~schema:collide.hash
          ~author:"collide"
          (form [ form [ atom "title"; atom "source" ] ])));
  ignore
    (expect_ok "write the collision neighbour"
       (Store.put store ~entity:entity_collide_other ~prev:None
          ~schema:collide_other.hash ~author:"collide"
          (form [ form [ atom "body"; atom "neighbour" ] ])));
  let collide_v2 =
    form
      [ atom "schema"; atom "collide_src"; form [ atom "version"; atom "2" ];
        form
          [ atom "from"; atom "1";
            form [ atom "rename"; atom "title"; atom "name" ] ];
        form [ atom "fields"; form [ atom "name"; atom ":string" ] ] ]
  in
  ignore
    (expect_ok "register the collision source v2"
       (Store.register_schema store collide_v2));
  check "the collision swap overwrote the neighbour table"
    (table_columns db "collide_src__midden_previous"
    = [ "body"; "entity"; "seq"; "author"; "at" ]);
  (match Db.q db "SELECT body FROM collide_src__midden_previous" with
  | [ row ] ->
      check "the collision swap lost the neighbour row"
        (text_of_row row 0 = "neighbour")
  | rows -> failf "the neighbour table has %d rows" (List.length rows));
  check "the collision swap moved the neighbour ref"
    (schema_ref_version db "collide_src__midden_previous" = Some 1);
  check "the collision swap did not produce the source v2 table"
    (table_columns db "collide_src"
    = [ "name"; "entity"; "seq"; "author"; "at" ]);
  check "a build table leaked after the collision swap"
    (internal_tables db "build" = []);
  check_global_log "after the collision swap" db;

  (* Reserved and over-long identifiers are refused before a value or a
     table is created. *)
  let reserved_name =
    form
      [ atom "schema"; atom "midden_internal_evil";
        form [ atom "version"; atom "1" ];
        form [ atom "fields"; form [ atom "title"; atom ":string" ] ] ]
  in
  (match Store.register_schema store reserved_name with
  | Error (Store.Bad_schema_name _) -> ()
  | Error error ->
      failf "a reserved schema name failed with %s"
        (Store.string_of_error error)
  | Ok _ -> failf "a reserved schema name was accepted");
  let long_name = String.make 64 'x' in
  let too_long =
    form
      [ atom "schema"; atom long_name; form [ atom "version"; atom "1" ];
        form [ atom "fields"; form [ atom "title"; atom ":string" ] ] ]
  in
  (match Store.register_schema store too_long with
  | Error (Store.Bad_schema_name _) -> ()
  | Error error ->
      failf "an over-long schema name failed with %s"
        (Store.string_of_error error)
  | Ok _ -> failf "an over-long schema name was accepted");
  check "a refused schema name left a ref"
    (schema_ref_version db "midden_internal_evil" = None
    && schema_ref_version db long_name = None);

  (* --- Phase 2 extensions --- *)

  (* 1. Lock-free kind-blind blob CAS, including schema bytes pre-stored as blob. *)
  let blob_bytes = "\x00\x01\x02tpack-raw-bytes\xf2" in
  let blob_hash = expect_ok "put_blob" (Store.put_blob store blob_bytes) in
  check "has_blob true" (expect_ok "has_blob" (Store.has_blob store blob_hash));
  check "blob_len matches"
    (expect_ok "blob_len" (Store.blob_len store blob_hash)
    = Some (String.length blob_bytes));
  check "get_blob matches"
    (expect_ok "get_blob" (Store.get_blob store blob_hash) = Some blob_bytes);
  check "has_blob false for missing"
    (not (expect_ok "has_blob missing" (Store.has_blob store (String.make 64 '0'))));
  (* Pre-storing a schema's exact bytes as a blob must not block register_schema or load_schemas. *)
  let preblob_schema_form =
    form
      [ atom "schema"; atom "preblob"; form [ atom "version"; atom "1" ];
        form [ atom "fields"; form [ atom "k"; atom ":string" ] ] ]
  in
  let preblob_parsed =
    expect_schema_ok "parse preblob schema" (Schema.of_csexp preblob_schema_form)
  in
  let preblob_bytes = Csexp.encode (Schema.to_csexp preblob_parsed) in
  let preblob_h = expect_ok "put_blob schema bytes" (Store.put_blob store preblob_bytes) in
  let preblob_reg =
    expect_ok "register preblob schema" (Store.register_schema store preblob_schema_form)
  in
  check "preblob schema hash matches blob hash" (preblob_reg.hash = preblob_h);
  let preblob_entity = Entity_id.of_key ~namespace:"preblob" "one" in
  ignore
    (expect_ok "write under preblob schema"
       (Store.put store ~entity:preblob_entity ~prev:None ~schema:preblob_reg.hash
          ~author:"alice" (form [ form [ atom "k"; atom "v" ] ])));
  Db.q_unit db "DROP TABLE IF EXISTS preblob CASCADE";

  (* 2. Canonical :optional field absence -> SQL NULL. *)
  let entity_opt = Entity_id.of_key ~namespace:"kitchen" "no-notes" in
  let kitchen_no_notes =
    form
      [ form [ atom "active"; atom "false" ];
        form [ atom "blob"; atom "b" ];
        form [ atom "labels"; form [] ];
        form [ atom "seen"; atom "2026-11-27T13:00:00Z" ];
        form [ atom "title"; atom "no notes" ] ]
  in
  ignore
    (expect_ok "write kitchen with omitted optional notes"
       (Store.put store ~entity:entity_opt ~prev:None ~schema:kitchen.hash
          ~author:"bob" kitchen_no_notes));
  (match
     Db.q ~params:[ Pgx.Value.of_string entity_opt ] db
       "SELECT notes FROM kitchen WHERE entity = $1::uuid"
   with
  | [ row ] -> check "omitted optional field did not project as SQL NULL" (cell row 0 = None)
  | rows -> failf "expected 1 kitchen optional row, got %d" (List.length rows));
  (match expect_ok "get kitchen with omitted optional" (Store.get store ~entity:entity_opt) with
  | Some s -> check "omitted optional did not round-trip" (s.document = kitchen_no_notes)
  | None -> failf "kitchen optional row disappeared");
  (* Replaying live heads through the same projection code keeps canonical
     absence as SQL NULL rather than inventing an empty value. *)
  let kitchen_with_absence = kitchen_rows db in
  Db.q_unit db "DELETE FROM kitchen";
  expect_ok "rebuild kitchen with omitted optional"
    (Store.rebuild_default_view store ~schema:kitchen.hash);
  check "replaying the default view lost canonical optional absence"
    (kitchen_rows db = kitchen_with_absence);

  (* 3. Durable Midden.Declarative projections (row-level + grouped aggregate + delete retraction). *)
  let card_open_form =
    form
      [ atom "projection"; atom "card_open";
        form [ atom "reads"; atom "card"; atom "3" ];
        form [ atom "where"; form [ atom "="; atom "done"; atom "false" ] ];
        form [ atom "columns"; atom "label"; atom "priority"; form [ atom "owner"; atom "author" ] ];
        form [ atom "index"; form [ atom "priority" ] ] ]
  in
  let p_open = expect_ok "define card_open" (Store.define_projection store card_open_form) in
  let p_open2 = expect_ok "define card_open idempotent" (Store.define_projection store card_open_form) in
  check "define_projection not idempotent" (p_open.form_hash = p_open2.form_hash);

  let card_counts_form =
    form
      [ atom "projection"; atom "card_counts";
        form [ atom "reads"; atom "card"; atom "3" ];
        form [ atom "group"; atom "done" ];
        form [ atom "aggregate"; form [ atom "count" ]; form [ atom "sum"; atom "priority" ] ] ]
  in
  ignore (expect_ok "define card_counts" (Store.define_projection store card_counts_form));

  let read_counts () =
    Db.q db "SELECT done, count, sum_priority FROM card_counts ORDER BY done"
    |> List.map (fun r -> (bool_of_row r 0, int_of_row r 1, int_of_row r 2))
  in
  let read_open () =
    Db.q db "SELECT entity::text, label, priority, owner FROM card_open ORDER BY entity::text"
    |> List.map (fun r -> (text_of_row r 0, cell r 1, int_of_row r 2, cell r 3))
  in

  let e_proj = Entity_id.of_key ~namespace:"card" "proj-1" in
  let card_v3_doc ~label ~done_ ~priority =
    form
      [ form [ atom "done"; atom (if done_ then "true" else "false") ];
        form [ atom "label"; atom label ];
        form [ atom "lane"; atom lane ];
        form [ atom "owner-email"; atom "p@example.invalid" ];
        form [ atom "priority"; atom (string_of_int priority) ];
        form [ atom "score"; atom "1" ] ]
  in
  let r_p1 =
    expect_ok "put proj card open"
      (Store.put store ~entity:e_proj ~prev:None ~schema:card_v3.hash
         ~author:"proj-a" (card_v3_doc ~label:"open item" ~done_:false ~priority:5))
  in
  check "card_open contains new open item"
    (List.exists (fun (e, l, p, o) -> e = e_proj && l = Some "open item" && p = 5 && o = Some "proj-a") (read_open ()));
  let counts_after_open = read_counts () in
  (* Flip from done=false to done=true: must retract from false and add to true, and remove from card_open. *)
  let r_p2 =
    expect_ok "flip proj card done"
      (Store.put store ~entity:e_proj ~prev:(Some r_p1.head) ~schema:card_v3.hash
         ~author:"proj-b" (card_v3_doc ~label:"done item" ~done_:true ~priority:7))
  in
  check "card_open did not retract flipped item"
    (not (List.exists (fun (e, _, _, _) -> e = e_proj) (read_open ())));
  let counts_after_flip = read_counts () in
  check "card_counts did not update on flip" (counts_after_flip <> counts_after_open);

  (* Rebuild both projections and verify exact equality with incremental state. *)
  let open_before_rebuild = read_open () in
  expect_ok "rebuild card_open" (Store.rebuild_projection store ~name:"card_open");
  expect_ok "rebuild card_counts" (Store.rebuild_projection store ~name:"card_counts");
  check "card_open incremental != rebuild" (read_open () = open_before_rebuild);
  check "card_counts incremental != rebuild" (read_counts () = counts_after_flip);

  (* 4. Store.delete tombstone: removes from default view, retracts from projections, keeps history. *)
  (match Store.delete store ~entity:e_proj ~prev:(Some r_p1.head) ~author:"proj-b" () with
  | Error (Store.Conflict _) -> ()
  | _ -> failf "stale delete was accepted");
  let del_r =
    expect_ok "delete proj card"
      (Store.delete store ~entity:e_proj ~prev:(Some r_p2.head) ~author:"proj-b"
         ~reason:"cleanup" ())
  in
  check "get after delete is not None"
    (expect_ok "get deleted" (Store.get store ~entity:e_proj) = None);
  (match expect_ok "head after delete" (Store.head store ~entity:e_proj) with
  | Some h -> check "tombstone head not None" (h.head = None && h.seq = del_r.seq)
  | None -> failf "tombstone head disappeared");
  check "default view still contains deleted entity"
    (card_v3_row db e_proj = None);
  check "history lost tombstone commit"
    (List.length (expect_ok "history after delete" (Store.history store ~entity:e_proj)) = 3);
  let counts_after_delete = read_counts () in
  expect_ok "rebuild card_counts after delete" (Store.rebuild_projection store ~name:"card_counts");
  check "card_counts after delete != rebuild" (read_counts () = counts_after_delete);
  check_global_log "after delete and projections" db;

  (* 5. Durable Midden.Subscriptions cursors. *)
  let cur0 =
    expect_ok "subscribe cards"
      (Store.subscribe store ~name:"card-watcher" ~after:0 ~schemas:[ "card" ])
  in
  check "cursor starts at 0" (cur0.after = 0);
  let evs = expect_ok "poll cards" (Store.poll store ~name:"card-watcher" ~limit:100 ()) in
  check "poll returned no card events" (List.length evs > 0);
  check "poll included tombstone event for card"
    (List.exists (fun (ev : Store.subscription_event) -> ev.commit.seq = del_r.seq) evs);
  let last_ev_seq = (List.nth evs (List.length evs - 1)).commit.seq in
  let cur1 = expect_ok "ack cards" (Store.ack store ~name:"card-watcher" ~seq:last_ev_seq) in
  check "ack did not advance cursor" (cur1.after = last_ev_seq);
  (match Store.ack store ~name:"card-watcher" ~seq:(last_ev_seq - 1) with
  | Error (Store.Stale_ack _) -> ()
  | _ -> failf "stale ack was accepted");
  let cur_again =
    expect_ok "idempotent subscribe preserves cursor"
      (Store.subscribe store ~name:"card-watcher" ~after:0 ~schemas:[ "card" ])
  in
  check "idempotent subscribe rewound cursor" (cur_again.after = last_ev_seq);
  check "poll after full ack not empty"
    (expect_ok "poll empty" (Store.poll store ~name:"card-watcher" ()) = []);

  (* 6. Peer sync: commits_window with LAG(chain) + apply_peer_window under ns/<peer>. *)
  (* A verifiable window is one namespace's contiguous log: LAG(chain) is
     partitioned by namespace, so every row carries the predecessor chain
     of its own namespace instead of the chain of whatever commit happens
     to precede it in the other namespace, which apply_peer_window would
     refuse as Corrupt. *)
  let win =
    expect_ok "commits_window local"
      (Store.commits_window store ~after_seq:0 ~limit:50 ())
  in
  check "commits_window returned empty" (List.length win > 0);
  (* A verifiable window carries the namespace's own predecessor chain for
     every row, so consecutive rows must link up inside the namespace. *)
  let rec check_window_chains = function
    | (a : Store.commit_window_row) :: (b :: _ as rest) ->
        check "commits_window prev_chain does not follow the namespace chain"
          (b.prev_chain = Some a.commit.chain);
        check_window_chains rest
    | _ -> ()
  in
  check_window_chains win;
  let applied =
    expect_ok "apply_peer_window"
      (Store.apply_peer_window store ~peer:"peer-a"
         ~blobs:[ (blob_hash, blob_bytes) ] win)
  in
  check "apply_peer_window applied wrong count" (applied = List.length win);
  let applied_again =
    expect_ok "apply_peer_window idempotent"
      (Store.apply_peer_window store ~peer:"peer-a" win)
  in
  check "apply_peer_window not idempotent" (applied_again = 0);
  let peer_heads = expect_ok "heads_in peer-a" (Store.heads_in store ~namespace:"ns/peer-a") in
  check "peer-a has no heads" (List.length peer_heads > 0);
  check "peer-a get_in finds entity"
    (expect_ok "get_in peer-a" (Store.get_in store ~namespace:"ns/peer-a" ~entity) <> None);
  (* Tampered peer commit must be rejected as Corrupt. *)
  let tampered =
    match win with
    | first_row :: _ ->
        [ { first_row with commit = { first_row.commit with chain = String.make 64 'f' } } ]
    | [] -> []
  in
  (match Store.apply_peer_window store ~peer:"peer-bad" tampered with
  | Error (Store.Corrupt _) -> ()
  | _ -> failf "tampered peer commit was accepted");
  (* A window whose rows are internally consistent but do not continue the
     peer namespace's stored chain is spliced, not verifiable, and must be
     refused before any row, seq, or head lands. *)
  let spliced_entity = "00000000-0000-4000-8000-0000000000bd" in
  let spliced_tx = "00000000-0000-4000-8000-0000000000be" in
  let spliced_commit =
    {
      Log_commits.seq = max_seq db + 1;
      entity = spliced_entity;
      prev = None;
      head = None;
      schema = None;
      author = "peer-a";
      actor = None;
      reason = None;
      tx = spliced_tx;
      at = "2026-11-27T12:00:00Z";
      chain =
        Log_commits.chain_hash ~prev_chain:None ~entity:spliced_entity
          ~prev:None ~head:None ~schema:None ~author:"peer-a" ~actor:None
          ~reason:None ~tx:spliced_tx ~at:"2026-11-27T12:00:00Z";
    }
  in
  let spliced : Store.commit_window_row =
    {
      commit = spliced_commit;
      prev_chain = None;
      schema_bytes = None;
      doc_bytes = None;
    }
  in
  (match Store.apply_peer_window store ~peer:"peer-a" [ spliced ] with
  | Error (Store.Corrupt _) -> ()
  | Error error ->
      failf "a spliced peer window failed with %s" (Store.string_of_error error)
  | Ok _ -> failf "a spliced peer window was accepted");
  check "a spliced peer window landed a head"
    (expect_ok "get_in spliced"
       (Store.get_in store ~namespace:"ns/peer-a" ~entity:spliced_entity)
    = None);

  (* Local log chain must remain completely intact after peer sync! *)
  check_global_log "after peer sync" db;

  (* Clean up rebuild_heads across namespaces too. *)
  let local_heads_before = expect_ok "local heads before rebuild2" (Store.heads store) in
  let peer_heads_before = expect_ok "peer heads before rebuild2" (Store.heads_in store ~namespace:"ns/peer-a") in
  expect_ok "rebuild_heads multi-ns" (Store.rebuild_heads store);
  check "rebuild_heads broke local heads"
    (expect_ok "local heads after rebuild2" (Store.heads store) = local_heads_before);
  check "rebuild_heads broke peer heads"
    (expect_ok "peer heads after rebuild2" (Store.heads_in store ~namespace:"ns/peer-a") = peer_heads_before);

  (* A real second process proves persistence across process death, not
     merely across a second pool in this process. Pass the exact expected
     state so the child cannot pass on a vaguer assertion. *)
  let final_history =
    expect_ok "read final history at restart" (Store.history store ~entity)
  in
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
  let final_label =
    match card_v3_row db entity with
    | Some (label, _, _, _, _) -> label
    | None -> failf "the final card has no v3 view row"; None
  in
  let restart_env =
    [
      "MIDDEN_RESTART_CHILD=1";
      "MIDDEN_RESTART_SEQ=" ^ string_of_int final_head.seq;
      "MIDDEN_RESTART_COMMITS=" ^ string_of_int (List.length final_history);
      "MIDDEN_RESTART_AUTHOR=" ^ final_stored.author;
      "MIDDEN_RESTART_SCHEMA=" ^ final_stored.schema;
      "MIDDEN_RESTART_LABEL="
      ^ (match final_label with Some label -> label | None -> "");
    ]
  in
  let environment =
    Unix.environment () |> Array.to_list
    |> List.filter (fun entry ->
           not
             (List.exists
                (fun prefix -> String.starts_with ~prefix entry)
                [ "MIDDEN_RESTART_CHILD="; "MIDDEN_RESTART_SEQ=";
                  "MIDDEN_RESTART_COMMITS="; "MIDDEN_RESTART_AUTHOR=";
                  "MIDDEN_RESTART_SCHEMA="; "MIDDEN_RESTART_LABEL=" ]))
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
  let expected_schema = getenv "MIDDEN_RESTART_SCHEMA" in
  let expected_label = getenv "MIDDEN_RESTART_LABEL" in
  let store = Store.connect (Store.config_from_env ()) in
  (match Store.get store ~entity with
  | Ok (Some stored) ->
      check "the restarted process saw the wrong seq" (stored.seq = expected_seq);
      check "the restarted process saw the wrong author"
        (stored.author = expected_author);
      check "the restarted process saw the wrong entity spelling"
        (stored.entity = entity);
      check "the restarted process saw the wrong schema"
        (stored.schema = expected_schema)
  | Ok None -> failf "the restarted process did not find the committed card"
  | Error error ->
      failf "the restarted process could not read: %s"
        (Store.string_of_error error));
  (match Store.history store ~entity with
  | Ok history ->
      check "the restarted process saw the wrong commit count"
        (List.length history = expected_commits);
      (match history with
      | newest :: _ ->
          check "history is not newest first" (newest.seq = expected_seq)
      | [] -> failf "the restarted process saw no history")
  | Error error ->
      failf "the restarted process could not read history: %s"
        (Store.string_of_error error));
  (* The swapped v3 default view is durable too, not only the log. *)
  let db = Db.init (Store.config_from_env ()) in
  Db.bootstrap db;
  match
    Db.q
      ~params:[ Pgx.Value.of_string entity ]
      db
      "SELECT label FROM card WHERE entity = $1::uuid"
  with
  | [ row ] ->
      check "the restarted process saw the wrong v3 view label"
        (text_of_row row 0 = expected_label)
  | [] -> failf "the restarted process saw no v3 view row"
  | _ -> failf "the restarted process saw multiple v3 view rows"

let () =
  (* The declared verification is "MIDDEN_TEST_PG=1 dune runtest --root=.
     midden/store --force". Only an unset variable may skip: any other
     spelling ("true", "TRUE", "") is a misconfigured gate that would
     otherwise report a vacuous green. *)
  (match Sys.getenv_opt "MIDDEN_TEST_PG" with
  | Some value when not (String.equal value "1") ->
      Printf.printf
        "store-integration: FAIL MIDDEN_TEST_PG=%s is not \"1\"; set \
         MIDDEN_TEST_PG=1 to run the durable store suite against Postgres, or \
         leave it unset to skip\n"
        value;
      exit 1
  | _ -> ());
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
