(* Black-box acceptance suite for M1
   (spec.midden.borg.acceptance#acceptance/milestones).

   Every one of the eleven M1 points is exercised end to end over the demo
   board (Midden_demo.Cards_board) and the public library modules only; no
   private representation is inspected. The suite prints one summary line
   so verify.sh counts it like every other suite. *)

open Midden
open Midden_demo

let failures = ref 0

let failf fmt =
  Printf.ksprintf
    (fun message ->
      incr failures;
      Printf.printf "acceptance-m1: FAIL %s\n" message)
    fmt

let check label condition = if not condition then failf "%s" label

let atom value = Csexp.Atom value
let form values = Csexp.List values
let pair key value = form [ atom key; value ]

(* Sorted keys, because a stored document is a canonical record. *)
let card_v1 ~title ~lane ~priority ~email =
  form
    [
      pair "lane" (atom lane);
      pair "owner-email" (atom email);
      pair "priority" (atom (string_of_int priority));
      pair "title" (atom title);
    ]

let card_v2 ~name ~lane ~priority ~status ~email =
  form
    [
      pair "lane" (atom lane);
      pair "name" (atom name);
      pair "owner-email" (atom email);
      pair "priority" (atom (string_of_int priority));
      pair "status" (atom status);
    ]

let card_v1_form =
  form
    [
      atom "schema"; atom "card"; form [ atom "version"; atom "1" ];
      form
        [
          atom "fields";
          form [ atom "title"; atom ":string" ];
          form [ atom "lane"; atom ":string" ];
          form [ atom "priority"; atom ":int" ];
          form [ atom "owner-email"; atom ":string"; atom ":personal" ];
        ];
    ]

let card_v2_form =
  form
    [
      atom "schema"; atom "card"; form [ atom "version"; atom "2" ];
      form
        [
          atom "from"; atom "1";
          form [ atom "rename"; atom "title"; atom "name" ];
          form [ atom "add"; atom "status"; atom ":string"; atom "open" ];
        ];
      form
        [
          atom "fields";
          form [ atom "name"; atom ":string" ];
          form [ atom "lane"; atom ":string" ];
          form [ atom "priority"; atom ":int" ];
          form [ atom "status"; atom ":string" ];
          form [ atom "owner-email"; atom ":string"; atom ":personal" ];
        ];
    ]

let register label board form =
  match Cards_board.register board form with
  | Ok (hash, board) -> (hash, board)
  | Error error ->
      failf "%s was refused: %s" label (Cards_board.string_of_error error);
      exit 1

let write label board ~entity ~prev ~schema_hash ~author ~reason ~tx doc =
  match
    Cards_board.write board ~entity ~prev ~schema_hash ~author ~reason ~tx
      ~at:"2026-12-02T12:00:00Z" doc
  with
  | Ok (commit, board) -> (commit, board)
  | Error error ->
      failf "%s was refused: %s" label (Cards_board.string_of_error error);
      exit 1

let head_of board entity =
  match List.rev (Cards_board.history board entity) with
  | [] -> None
  | commit :: _ -> commit.Log_commits.head

(* --------------------------------------------------------------- 1 and 2 *)

let check_register_write_read_history board h1 =
  (* 1. register card v1; write and read cards; history shows author and
     reason. *)
  (match Cards_board.default_view board h1 with
  | Ok _ -> ()
  | Error error ->
      failf "the v1 default view: %s" (Cards_board.string_of_error error));
  let commit, board =
    write "card-1" board ~entity:"card-1" ~prev:None ~schema_hash:h1
      ~author:"ana" ~reason:"seed" ~tx:"tx-1"
      (card_v1 ~title:"First card" ~lane:"todo" ~priority:1
         ~email:"ana@example.com")
  in
  check "a create did not take the first seq" (commit.Log_commits.seq = 1);
  (match Cards_board.read board ~entity:"card-1" with
  | None -> failf "a written card was not readable"
  | Some (_, document) ->
      check "the read did not return the written document"
        (document
        = card_v1 ~title:"First card" ~lane:"todo" ~priority:1
            ~email:"ana@example.com"));
  let history = Cards_board.history board "card-1" in
  check "history did not show exactly one commit" (List.length history = 1);
  (match history with
  | [ only ] ->
      check "history lost the author" (only.Log_commits.author = "ana");
      check "history lost the reason" (only.Log_commits.reason = Some "seed")
  | _ -> ());
  board

(* 2. two concurrent writers on one card: one wins, one gets CONFLICT with
   the current head. *)
let check_conflict board h1 =
  let _, board =
    write "card-2" board ~entity:"card-2" ~prev:None ~schema_hash:h1
      ~author:"bo" ~reason:"import" ~tx:"tx-2"
      (card_v1 ~title:"Second card" ~lane:"todo" ~priority:2
         ~email:"bo@example.com")
  in
  (* A racing writer that read the same empty head must now lose, and must
     be told the current head. *)
  let stale =
    Cards_board.write board ~entity:"card-2" ~prev:None ~schema_hash:h1
      ~author:"cy" ~reason:"race" ~tx:"tx-3" ~at:"2026-12-02T12:00:01Z"
      (card_v1 ~title:"Racing card" ~lane:"done" ~priority:9
         ~email:"cy@example.com")
  in
  (match stale with
  | Ok _ -> failf "a concurrent writer on one card was accepted"
  | Error (Cards_board.Conflict reported) ->
      let current = head_of board "card-2" in
      check "the conflict reported no current head" (current <> None);
      check "the conflict did not report the current head" (reported = current)
  | Error _ -> failf "the losing writer got the wrong error");
  (* The winner's write still stands, unchanged. *)
  (match Cards_board.read board ~entity:"card-2" with
  | Some (commit, _) ->
      check "the conflict disturbed the winning commit"
        (commit.Log_commits.author = "bo")
  | None -> failf "the winning card vanished after a conflict");
  board

(* --------------------------------------------------------------------- 3 *)

let check_lens board =
  (* 3. register card v2 with a rename and an add; v1 documents read as v2;
     no row was rewritten. *)
  (match Cards_board.read_as board ~entity:"card-1" ~version:2 with
  | Error error ->
      failf "a v1 document did not read as v2: %s"
        (Cards_board.string_of_error error)
  | Ok document ->
      check "the rename did not land in the v2 read"
        (Cards_board.field_value document "name" = Some (atom "First card"));
      check "the added field did not default in the v2 read"
        (Cards_board.field_value document "status" = Some (atom "open"));
      check "the v2 read moved a field it did not name"
        (Cards_board.field_value document "owner-email"
        = Some (atom "ana@example.com")));
  (* No row was rewritten: the value the v1 commit names is still the v1
     document, byte for byte. *)
  let head = Option.get (head_of board "card-1") in
  (match Values.get board.Cards_board.values head with
  | Some (Values.Doc, bytes) ->
      check "the v2 read rewrote the v1 row"
        (Bytes.to_string bytes
        = Csexp.encode
            (card_v1 ~title:"First card" ~lane:"todo" ~priority:1
               ~email:"ana@example.com"))
  | _ -> failf "the v1 row is not in the value store");
  board

(* --------------------------------------------------------------- 4 and 7 *)

let rows_of board ~version =
  List.fold_left
    (fun table (_, (commit : Log_ordering.write)) ->
      match
        Cards_board.read_as board ~entity:commit.Log_ordering.entity ~version
      with
      | Error _ -> table
      | Ok document ->
          Cards_board.upsert table commit.Log_ordering.entity
            (Cards_board.row_of_document commit.Log_ordering.entity document))
    Projection.empty (Cards_board.commits board)

let swap_in state name table =
  match Rebuild.begin_build state name table with
  | Error _ -> state
  | Ok building -> (
      match Rebuild.swap building name with Ok swapped -> swapped | Error _ -> state)

let check_rebuild_and_swap board =
  (* 4. a projection on v1 rebuilds as v2 beside the old table and swaps
     with no downtime for readers. *)
  let v1_table = rows_of board ~version:1 in
  let v2_table = rows_of board ~version:2 in
  check "the v1 build lost a v1 card" (List.length (Projection.fold v1_table) = 2);
  check "the v2 build lost a card" (List.length (Projection.fold v2_table) = 4);
  let live_v1 = swap_in Rebuild.empty "cards" v1_table in
  check "the first build was not promoted"
    (Rebuild.live live_v1 "cards" = Some v1_table);
  let building = swap_in live_v1 "cards" v2_table in
  check "the v2 table did not become live"
    (Rebuild.live building "cards" = Some v2_table);
  check "the v1 table was not kept as previous"
    (Rebuild.previous building "cards" = Some v1_table);
  (* A second build over one live name is refused, so two swaps can never
     race each other. *)
  let in_flight =
    match Rebuild.begin_build live_v1 "cards" v2_table with
    | Ok state -> state
    | Error _ -> failf "a first build was refused"; live_v1
  in
  (match Rebuild.begin_build in_flight "cards" v2_table with
  | Error (Rebuild.Busy _) -> ()
  | Ok _ -> failf "a second build over one live name was accepted"
  | Error _ -> failf "a second build was refused with the wrong error");
  (match Rebuild.swap in_flight "cards" with
  | Ok swapped ->
      check "the promoted table is not the built one"
        (Rebuild.live swapped "cards" = Some v2_table)
  | Error _ -> failf "the built table could not be swapped");
  building

let check_default_view board h1 h2 =
  (* 7. registering card v1 creates its default view with typed columns and
     no projection code; v2 rebuilds and swaps it. *)
  let names columns =
    List.map
      (fun (column : Default_views.column) -> column.Default_views.name)
      columns
  in
  let columns_of label hash =
    match Cards_board.default_view board hash with
    | Ok columns -> columns
    | Error error ->
        failf "%s: %s" label (Cards_board.string_of_error error);
        []
  in
  let v1_columns = columns_of "the v1 default view" h1 in
  let v2_columns = columns_of "the v2 default view" h2 in
  let has name columns = List.mem name (names columns) in
  let typ name columns =
    List.find_map
      (fun (column : Default_views.column) ->
        if String.equal column.Default_views.name name then
          Some (Default_views.string_of_sql_type column.Default_views.typ)
        else None)
      columns
  in
  check "the v1 default view lacks a declared column"
    (has "title" v1_columns && has "priority" v1_columns
    && has "entity" v1_columns);
  check "the v1 default view mistyped a column"
    (typ "title" v1_columns = Some "text" && typ "priority" v1_columns = Some "bigint");
  check "the v2 default view kept the renamed column" (not (has "title" v2_columns));
  check "the v2 default view lacks the rename"
    (typ "name" v2_columns = Some "text");
  check "the v2 default view lacks the added column"
    (typ "status" v2_columns = Some "text");
  (* The same stable name is rebuilt and swapped, so readers of the default
     view never see a gap. *)
  let v1_rows = rows_of board ~version:1 in
  let v2_rows = rows_of board ~version:2 in
  let live = swap_in Rebuild.empty "default-card" v1_rows in
  let swapped = swap_in live "default-card" v2_rows in
  check "the default view did not swap"
    (Rebuild.live swapped "default-card" = Some v2_rows);
  check "the default view kept no previous build"
    (Rebuild.previous swapped "default-card" = Some v1_rows)

(* --------------------------------------------------------------------- 5 *)

let check_heads_rebuilt board =
  (* 5. drop heads, rebuild from commits, and it compares equal. *)
  let folded =
    List.fold_left
      (fun acc (seq, (commit : Log_ordering.write)) ->
        let head =
          {
            Log_refs.entity = commit.Log_ordering.entity;
            head = commit.Log_ordering.head;
            schema = commit.Log_ordering.schema;
            seq;
          }
        in
        match Log_refs.advance acc head with Ok acc -> acc | Error _ -> acc)
      Log_refs.empty (Cards_board.commits board)
  in
  let rebuilt = Log_refs.fold (Cards_board.heads board) in
  check "a rebuilt heads index differs from the folded log"
    (rebuilt = Log_refs.fold folded);
  check "the rebuild lost an entity" (List.length rebuilt = 4);
  check "rebuilding heads twice is not deterministic"
    (rebuilt = Log_refs.fold (Cards_board.heads board));
  List.iter
    (fun (head : Log_refs.head) ->
      match Log_refs.find folded head.Log_refs.entity with
      | Some expected -> check "the rebuilt head moved" (expected = head)
      | None -> failf "the rebuild invented %s" head.Log_refs.entity)
    rebuilt

(* --------------------------------------------------------------------- 6 *)

let check_subscriber_resume board =
  (* 6. a subscriber killed mid-stream resumes from its cursor with no gaps
     and no duplicates. *)
  (* Every commit on this board is a card commit, so the subscription filter
     matches all of them. *)
  let stream =
    List.map
      (fun (seq, (commit : Log_ordering.write)) ->
        let schema =
          match commit.Log_ordering.schema with
          | None -> "card"
          | Some hash -> (
              match Cards_board.schema_name board hash with
              | Some name -> name
              | None -> "card")
        in
        (seq, schema, seq))
      (Cards_board.commits board)
  in
  let subscribe label subs after =
    match
      Subscriptions.subscribe subs ~name:"feed" ~after ~schemas:[ "card" ]
    with
    | Ok subs -> subs
    | Error _ ->
        failf "%s was refused" label;
        subs
  in
  let fresh = subscribe "the fresh subscriber" Subscriptions.empty 0 in
  let first = Subscriptions.pending fresh ~name:"feed" stream in
  check "the fresh subscriber saw the wrong number of commits"
    (List.length first = 4);
  check "the fresh subscriber did not start at seq 1"
    (match first with (seq, _, _) :: _ -> seq = 1 | [] -> false);
  (* The subscriber processes two commits and is killed. *)
  let acked =
    match Subscriptions.ack fresh ~name:"feed" ~seq:2 with
    | Ok acked -> acked
    | Error _ -> failf "an acknowledgement was refused"; fresh
  in
  (* Restarting means subscribing again, at the cursor the killed process
     had recorded. *)
  let recorded =
    match Subscriptions.cursor_of acked "feed" with
    | Some cursor -> cursor.after
    | None -> failf "the killed subscriber recorded no cursor"; 0
  in
  let resumed = subscribe "the restarted subscriber" Subscriptions.empty recorded in
  (match Subscriptions.cursor_of resumed "feed" with
  | Some cursor -> check "the cursor did not survive the restart" (cursor.after = 2)
  | None -> failf "the restarted subscriber has no cursor");
  let again = Subscriptions.pending resumed ~name:"feed" stream in
  let seqs = List.map (fun (seq, _, _) -> seq) again in
  check "the restart skipped a commit" (seqs = [ 3; 4 ]);
  let before = List.map (fun (seq, _, _) -> seq) first in
  let delivered = List.filter (fun seq -> seq <= 2) before @ seqs in
  check "the resumed stream is not exactly the log"
    (delivered = [ 1; 2; 3; 4 ]);
  (* An acknowledgement never rewinds, so a duplicate cannot be acked twice. *)
  (match Subscriptions.ack resumed ~name:"feed" ~seq:2 with
  | Error _ -> ()
  | Ok _ -> failf "a stale acknowledgement rewound the cursor")

(* --------------------------------------------------------------------- 8 *)

let lane_of table lane =
  match Projection.get table lane with
  | None -> 0
  | Some row -> (
      match List.assoc_opt "count" row with
      | Some (Projection.Int count) -> count
      | Some _ | None ->
          failf "lane %s has no integer count" lane;
          0)

let check_declarative board h2 =
  (* 8. a declarative projection with a where clause, an index, and a
     retractable aggregate (count per lane) stays correct when a card moves
     lanes. *)
  let declaration =
    form
      [
        atom "projection"; atom "lane-counts";
        form [ atom "reads"; atom "card"; atom "2" ];
        form [ atom "group"; atom "lane" ];
        form
          [
            atom "where";
            form [ atom "not"; form [ atom "="; atom "status"; atom "\"done\"" ] ];
          ];
        form [ atom "columns"; atom "lane" ];
        form [ atom "index"; form [ atom "lane" ] ];
        form [ atom "aggregate"; form [ atom "count" ] ];
      ]
  in
  let declarative =
    match Declarative.of_csexp declaration with
    | Ok declarative -> declarative
    | Error error ->
        failf "the declaration was refused: %s"
          (Declarative.string_of_error error);
        exit 1
  in
  check "the where clause was not read" (declarative.Declarative.where <> None);
  check "the group was not read" (declarative.Declarative.group = [ "lane" ]);
  check "the index was not read" (declarative.Declarative.index = [ [ "lane" ] ]);
  check "the aggregate is not a retractable count"
    (declarative.Declarative.aggregates = [ Declarative.Count ]);
  let where = declarative.Declarative.where in
  let counts = Cards_board.lane_counts ?where board in
  check "the where clause let a done card into the count"
    (lane_of counts "done" = 0);
  check "the initial todo count is wrong" (lane_of counts "todo" = 2);
  check "the initial doing count is wrong" (lane_of counts "doing" = 1);
  (* Move one card out of todo: the aggregate retracts, it is not recomputed
     from a stale row. *)
  let _, moved =
    write "the lane move" board ~entity:"card-1"
      ~prev:(head_of board "card-1") ~schema_hash:h2 ~author:"cy"
      ~reason:"move-lane" ~tx:"tx-move"
      (card_v2 ~name:"First card" ~lane:"doing" ~priority:1 ~status:"open"
         ~email:"ana@example.com")
  in
  let after = Cards_board.lane_counts ?where moved in
  check "the retracted lane still counts the moved card" (lane_of after "todo" = 1);
  check "the target lane did not gain the moved card"
    (lane_of after "doing" = 2);
  check "the excluded lane was counted" (lane_of after "done" = 0);
  (* The folded aggregate equals a from-scratch count of the live heads:
     that equality is what makes Add/Subtract retractable. *)
  let fresh =
    List.fold_left
      (fun table (head : Log_refs.head) ->
        match (head.Log_refs.head, Cards_board.card_row moved head.Log_refs.entity) with
        | None, _ | _, None -> table
        | Some _, Some row ->
            if not (Cards_board.keep where row) then table
            else
              let lane =
                match List.assoc_opt "lane" row with
                | Some (Projection.Text lane) -> lane
                | _ -> ""
              in
              (match Projection.get table lane with
              | None ->
                  Cards_board.upsert table lane
                    [ ("lane", Projection.Text lane); ("count", Projection.Int 1) ]
              | Some _ ->
                  Cards_board.apply table
                    [ Projection.Add { key = lane; column = "count"; delta = 1 } ]))
      Projection.empty
      (Log_refs.fold (Cards_board.heads moved))
  in
  check "the folded count differs from a fresh count of the heads"
    (Projection.fold after = Projection.fold fresh);
  moved

(* --------------------------------------------------------------------- 9 *)

let priority_projection board =
  List.fold_left
    (fun table (_, (commit : Log_ordering.write)) ->
      match Cards_board.card_row board commit.Log_ordering.entity with
      | None -> table
      | Some row ->
          let priority =
            match List.assoc_opt "priority" row with
            | Some (Projection.Int priority) -> priority
            | _ -> 0
          in
          Cards_board.upsert table commit.Log_ordering.entity
            [
              ("entity", Projection.Text commit.Log_ordering.entity);
              ("priority", Projection.Int priority);
            ])
    Projection.empty (Cards_board.commits board)

let check_join board =
  (* 9. a join view over two projections survives a rebuild-and-swap of
     either side. *)
  let cards = Cards_board.cards board in
  let priority = priority_projection board in
  let joined = Cards_board.join cards priority in
  check "the join lost a row" (List.length joined = 4);
  List.iter
    (fun (_, row) ->
      check "the join dropped a left column" (List.mem_assoc "lane" row);
      check "the join dropped a right column" (List.mem_assoc "priority" row))
    joined;
  (* Rebuild and swap the right side of the join. *)
  let right_side =
    swap_in (swap_in Rebuild.empty "priority" priority) "priority" priority
  in
  (match Rebuild.live right_side "priority" with
  | Some right ->
      check "the join changed when its right side swapped"
        (Cards_board.join cards right = joined)
  | None -> failf "the priority side was not live after the swap");
  (* And the left side. *)
  let left_side =
    swap_in (swap_in Rebuild.empty "cards" cards) "cards" cards
  in
  match Rebuild.live left_side "cards" with
  | Some left ->
      check "the join changed when its left side swapped"
        (Cards_board.join left priority = joined)
  | None -> failf "the cards side was not live after the swap"

(* -------------------------------------------------------------------- 10 *)

let check_failure board =
  (* 10. a projection whose program fails on one commit halts as unhealthy
     at that seq, other projections keep running, and a fixed version
     rebuilds past it. *)
  let failing (commit : Cards_board.commit) table =
    if commit.Log_commits.seq = 3 then Error "program refused commit 3"
    else Cards_board.card_program board commit table
  in
  let table, health = Cards_board.replay board ~program:failing in
  check "the failing projection stayed healthy" (not (Health.is_healthy health));
  check "the failure did not halt at the failing seq" (Health.last_good health = 2);
  (match health with
  | Health.Unhealthy { seq; error; _ } ->
      check "the halt point is the wrong seq" (seq = 3);
      check "the halt point lost the program's error"
        (error = "program refused commit 3")
  | Health.Healthy _ -> ());
  check "the halting projection kept rows past its halt point"
    (List.length (Projection.fold table) = 2);
  (* Another projection over the same log is unaffected. *)
  check "the other projection stopped too"
    (List.length (Projection.fold (Cards_board.cards board)) = 4);
  (* A fixed program rebuilds from seq 0 and passes the failing commit. *)
  let fixed, health =
    Cards_board.replay board ~program:(Cards_board.card_program board)
  in
  check "the fixed projection is unhealthy" (Health.is_healthy health);
  check "the fixed rebuild did not reach the last seq"
    (Health.last_good health = 5);
  check "the fixed rebuild lost a row"
    (Projection.fold fixed = Projection.fold (Cards_board.cards board))

(* -------------------------------------------------------------------- 11 *)

let check_personal board h1 h2 =
  (* 11. a :personal field appears in no projection table. *)
  let v1 = Option.get (Cards_board.schema_of_hash board h1) in
  check "the declared :personal field is not personal"
    (Personal.is_personal v1 "owner-email");
  (match Personal.projectable v1 "owner-email" with
  | Error (Personal.Personal_field name) ->
      check "the refusal names the wrong field" (name = "owner-email")
  | Ok () -> failf "a projection was allowed to read a :personal field");
  check "a plain field was refused as personal"
    (Personal.projectable v1 "title" = Ok ());
  (* No projection row carries the field, in any table, on any side. *)
  List.iter
    (fun (label, table) ->
      List.iter
        (fun (_, row) ->
          check (label ^ " carries a :personal column")
            (not (List.mem_assoc "owner-email" row)))
        (Projection.fold table))
    [
      ("the cards projection", Cards_board.cards board);
      ("the lane count", Cards_board.lane_counts board);
      ("the priority projection", priority_projection board);
      ( "the join",
        Cards_board.of_rows
          (Cards_board.join (Cards_board.cards board) (priority_projection board)) );
    ];
  (* Nor does a default view's column plan expose it, at v1 or v2. *)
  List.iter
    (fun (label, hash) ->
      match Cards_board.default_view board hash with
      | Error error -> failf "%s: %s" label (Cards_board.string_of_error error)
      | Ok columns ->
          List.iter
            (fun (column : Default_views.column) ->
              check (label ^ " exposes a :personal column")
                (column.Default_views.name <> "owner-email"))
            columns)
    [ ("the v1 default view", h1); ("the v2 default view", h2) ];
  (* The only value a program may see is the opaque handle, and that is not
     the plaintext. *)
  let handle = Personal.handle ~entity:"card-1" ~field:"owner-email" in
  check "the personal handle leaks the plaintext"
    (handle <> "ana@example.com")

(* ------------------------------------------------------------------------ *)

let () =
  let h1, board = register "card v1" Cards_board.empty card_v1_form in
  let board = check_register_write_read_history board h1 in
  let board = check_conflict board h1 in
  let h2, board = register "card v2" board card_v2_form in
  let board = check_lens board in
  (* Two more cards under v2: one in a counted lane, one already done, so
     the where clause has a card to exclude. *)
  let _, board =
    write "card-3" board ~entity:"card-3" ~prev:None ~schema_hash:h2
      ~author:"ana" ~reason:"seed" ~tx:"tx-4"
      (card_v2 ~name:"Third card" ~lane:"doing" ~priority:3 ~status:"open"
         ~email:"dee@example.com")
  in
  let _, board =
    write "card-4" board ~entity:"card-4" ~prev:None ~schema_hash:h2
      ~author:"bo" ~reason:"seed" ~tx:"tx-5"
      (card_v2 ~name:"Fourth card" ~lane:"done" ~priority:4 ~status:"done"
         ~email:"eve@example.com")
  in
  ignore (check_rebuild_and_swap board);
  check_default_view board h1 h2;
  check_heads_rebuilt board;
  check_subscriber_resume board;
  check_personal board h1 h2;
  let board = check_declarative board h2 in
  check_join board;
  check_failure board;
  if !failures > 0 then begin
    Printf.printf "acceptance-m1: %d failure(s)\n" !failures;
    exit 1
  end;
  Printf.printf "acceptance-m1: ok\n"
