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

let expect_ok label = function
  | Ok value -> value
  | Error error ->
      failf "%s was refused: %s" label (Cards_board.string_of_error error);
      exit 1

let expect_rebuild label = function
  | Ok value -> value
  | Error error ->
      failf "%s failed: %s" label (Rebuild.string_of_error error);
      exit 1

let register label board form =
  expect_ok label (Cards_board.register board form)

let write label board ~entity ~prev ~schema_hash ~author ~reason ~tx doc =
  expect_ok label
    (Cards_board.write board ~entity ~prev ~schema_hash ~author ~reason ~tx
       ~at:"2026-12-02T12:00:00Z" doc)

let head_of board entity =
  match List.rev (Cards_board.history board entity) with
  | [] -> None
  | commit :: _ -> commit.Log_commits.head

let swap_in label state name table =
  let building = expect_rebuild (label ^ " begin_build") (Rebuild.begin_build state name table) in
  expect_rebuild (label ^ " swap") (Rebuild.swap building name)

let column_names columns =
  List.map (fun (column : Default_views.column) -> column.Default_views.name) columns

let column_type name columns =
  List.find_map
    (fun (column : Default_views.column) ->
      if String.equal column.Default_views.name name then
        Some (Default_views.string_of_sql_type column.Default_views.typ)
      else None)
    columns

(* --------------------------------------------------------------- 1 and 2 *)

let check_register_write_read_history board h1 =
  (* 1. register card v1; write and read cards; history shows author and
     reason. *)
  ignore (expect_ok "the v1 default view" (Cards_board.default_view board h1));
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

(* --------------------------------------------------------------------- 7 *)

let check_default_view_v1 board h1 =
  (* 7 (v1). registering card v1 creates its default view automatically with
     typed columns (including metadata seq/author/at, omitting :personal)
     and materialized rows, with no projection code. *)
  let expected_columns = expect_ok "v1 column plan" (Cards_board.default_view board h1) in
  check "the v1 default view has no previous build yet"
    (Cards_board.previous_default_view board "card" = None);
  match Cards_board.live_default_view board "card" with
  | None ->
      failf "registering card v1 did not materialize a live default view";
      Projection.empty
  | Some view ->
      check "the v1 default view recorded the wrong version" (view.version = 1);
      check "the v1 default view columns do not match column_plan"
        (view.columns = expected_columns);
      check "the v1 default view column order is wrong"
        (column_names view.columns
        = [ "lane"; "priority"; "title"; "entity"; "seq"; "author"; "at" ]);
      check "the v1 default view mistyped a column"
        (column_type "title" view.columns = Some "text"
        && column_type "priority" view.columns = Some "bigint"
        && column_type "entity" view.columns = Some "uuid"
        && column_type "seq" view.columns = Some "bigint"
        && column_type "author" view.columns = Some "text"
        && column_type "at" view.columns = Some "timestamptz");
      check "the v1 default view exposes :personal owner-email"
        (not (List.mem "owner-email" (column_names view.columns)));
      check "the v1 default view lost a v1 card row"
        (List.length (Projection.fold view.table) = 2);
      (match Projection.get view.table "card-1" with
      | None -> failf "card-1 is missing from the v1 default view"
      | Some row ->
          check "the v1 default view row columns do not match column_plan"
            (List.map fst row = column_names view.columns);
          check "the v1 default view row lost title"
            (List.assoc_opt "title" row = Some (Projection.Text "First card"));
          check "the v1 default view row lost seq"
            (List.assoc_opt "seq" row = Some (Projection.Int 1));
          check "the v1 default view row lost author"
            (List.assoc_opt "author" row = Some (Projection.Text "ana"));
          check "the v1 default view row lost at"
            (List.assoc_opt "at" row = Some (Projection.Text "2026-12-02T12:00:00Z"));
          check "the v1 default view row leaked :personal owner-email"
            (not (List.mem_assoc "owner-email" row)));
      view.table

let check_default_view_v2 board h2 v1_table_before_swap =
  (* 7 (v2). registering card v2 rebuilds the default view through the lens
     and swaps it atomically, preserving v1 as previous. *)
  let expected_columns = expect_ok "v2 column plan" (Cards_board.default_view board h2) in
  (match Cards_board.live_default_view board "card" with
  | None -> failf "registering card v2 lost the live default view"
  | Some view ->
      check "the v2 default view recorded the wrong version" (view.version = 2);
      check "the v2 default view columns do not match column_plan"
        (view.columns = expected_columns);
      check "the v2 default view column order is wrong"
        (column_names view.columns
        = [ "lane"; "name"; "priority"; "status"; "entity"; "seq"; "author"; "at" ]);
      check "the v2 default view kept the renamed title column"
        (not (List.mem "title" (column_names view.columns)));
      check "the v2 default view exposes :personal owner-email"
        (not (List.mem "owner-email" (column_names view.columns)));
      check "the v2 default view mistyped a column"
        (column_type "name" view.columns = Some "text"
        && column_type "status" view.columns = Some "text"
        && column_type "priority" view.columns = Some "bigint"
        && column_type "seq" view.columns = Some "bigint"
        && column_type "author" view.columns = Some "text"
        && column_type "at" view.columns = Some "timestamptz");
      check "the v2 default view did not replay existing v1 cards"
        (List.length (Projection.fold view.table) = 2);
      (match Projection.get view.table "card-1" with
      | None -> failf "card-1 is missing from the rebuilt v2 default view"
      | Some row ->
          check "the v2 default view row columns do not match column_plan"
            (List.map fst row = column_names view.columns);
          check "the v2 default view row did not lens title -> name"
            (List.assoc_opt "name" row = Some (Projection.Text "First card"));
          check "the v2 default view row did not default status"
            (List.assoc_opt "status" row = Some (Projection.Text "open"));
          check "the v2 default view row lost seq"
            (List.assoc_opt "seq" row = Some (Projection.Int 1));
          check "the v2 default view row lost author"
            (List.assoc_opt "author" row = Some (Projection.Text "ana"));
          check "the v2 default view row lost at"
            (List.assoc_opt "at" row = Some (Projection.Text "2026-12-02T12:00:00Z"));
          check "the v2 default view row kept old title column"
            (not (List.mem_assoc "title" row));
          check "the v2 default view row leaked :personal owner-email"
            (not (List.mem_assoc "owner-email" row))));
  match Cards_board.previous_default_view board "card" with
  | None -> failf "swapping card v2 default view did not retain previous v1 table"
  | Some prev ->
      check "the previous default view is not v1" (prev.version = 1);
      check "the previous default view table changed during v2 swap"
        (prev.table = v1_table_before_swap)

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

(* --------------------------------------------------------------------- 4 *)

let check_rebuild_and_swap board =
  (* 4. a projection on v1 rebuilds as v2 beside the old table and swaps
     with no downtime for readers. *)
  let v1_table =
    expect_ok "v1 projection build" (Cards_board.cards_at_version ~version:1 board)
  in
  let v2_table =
    expect_ok "v2 projection build" (Cards_board.cards_at_version ~version:2 board)
  in
  check "the v1 build lost a v1 card" (List.length (Projection.fold v1_table) = 2);
  check "the v2 build lost a card" (List.length (Projection.fold v2_table) = 4);
  (* Verify v1 rows genuinely project v1 fields (title, not name/status) and
     v2 rows genuinely project v2 fields (name/status, not title). *)
  (match Projection.get v1_table "card-1" with
  | None -> failf "card-1 missing from v1 projection"
  | Some row ->
      check "v1 projection did not project v1 title"
        (List.assoc_opt "title" row = Some (Projection.Text "First card"));
      check "v1 projection unexpectedly carries v2 name"
        (not (List.mem_assoc "name" row));
      check "v1 projection unexpectedly carries v2 status"
        (not (List.mem_assoc "status" row));
      check "v1 projection leaked :personal owner-email"
        (not (List.mem_assoc "owner-email" row)));
  (match Projection.get v2_table "card-1" with
  | None -> failf "card-1 missing from v2 projection"
  | Some row ->
      check "v2 projection did not project lensed name"
        (List.assoc_opt "name" row = Some (Projection.Text "First card"));
      check "v2 projection did not project defaulted status"
        (List.assoc_opt "status" row = Some (Projection.Text "open"));
      check "v2 projection kept dropped v1 title"
        (not (List.mem_assoc "title" row));
      check "v2 projection leaked :personal owner-email"
        (not (List.mem_assoc "owner-email" row)));
  let live_v1 = swap_in "v1 cards" Rebuild.empty "cards" v1_table in
  check "the first build was not promoted"
    (Rebuild.live live_v1 "cards" = Some v1_table);
  (* Begin building v2 beside v1: readers must keep seeing v1_table with
     zero downtime while the v2 build is in flight. *)
  let in_flight =
    expect_rebuild "v2 cards begin_build"
      (Rebuild.begin_build live_v1 "cards" v2_table)
  in
  check "readers lost v1_table while v2 build was in flight"
    (Rebuild.live in_flight "cards" = Some v1_table);
  check "previous was populated before swap completed"
    (Rebuild.previous in_flight "cards" = None);
  (* A second build over one live name is refused, so two swaps can never
     race each other. *)
  (match Rebuild.begin_build in_flight "cards" v2_table with
  | Error (Rebuild.Busy "cards") -> ()
  | Ok _ -> failf "a second build over one live name was accepted"
  | Error _ -> failf "a second build was refused with the wrong error");
  let swapped = expect_rebuild "v2 cards swap" (Rebuild.swap in_flight "cards") in
  check "the promoted table is not v2_table"
    (Rebuild.live swapped "cards" = Some v2_table);
  check "the v1 table was not kept as previous"
    (Rebuild.previous swapped "cards" = Some v1_table);
  swapped

(* --------------------------------------------------------------------- 5 *)

let check_heads_rebuilt board =
  (* 5. drop heads, rebuild from commits, and it compares equal — run after
     card-1 has multiple commits so head overwriting is genuinely tested. *)
  check "card-1 must have multiple commits before heads rebuild test"
    (List.length (Cards_board.history board "card-1") = 2);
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
        match Log_refs.advance acc head with
        | Ok acc -> acc
        | Error err ->
            failf "Log_refs.advance failed at seq %d: %s" seq
              (Log_refs.string_of_error err);
            exit 1)
      Log_refs.empty (Cards_board.commits board)
  in
  let rebuilt_refs = expect_ok "heads rebuild" (Cards_board.heads board) in
  let rebuilt = Log_refs.fold rebuilt_refs in
  check "a rebuilt heads index differs from the folded log"
    (rebuilt = Log_refs.fold folded);
  check "the rebuild lost an entity" (List.length rebuilt = 4);
  let rebuilt_again = expect_ok "second heads rebuild" (Cards_board.heads board) in
  check "rebuilding heads twice is not deterministic"
    (rebuilt = Log_refs.fold rebuilt_again);
  (match Log_refs.find rebuilt_refs "card-1" with
  | None -> failf "card-1 missing from rebuilt heads"
  | Some head ->
      check "rebuilt head for card-1 did not overwrite seq 1 with seq 5"
        (head.Log_refs.seq = 5);
      check "rebuilt head hash for card-1 is not its latest head"
        (head.Log_refs.head = head_of board "card-1"));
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

let fresh_lane_counts ?where board =
  let refs = expect_ok "fresh heads" (Cards_board.heads board) in
  List.fold_left
    (fun table (head : Log_refs.head) ->
      match (head.Log_refs.head, expect_ok "fresh card_row" (Cards_board.card_row board head.Log_refs.entity)) with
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
                expect_ok "fresh lane upsert"
                  (Cards_board.upsert table lane
                     [ ("lane", Projection.Text lane); ("count", Projection.Int 1) ])
            | Some _ ->
                expect_ok "fresh lane add"
                  (Cards_board.apply table
                     [ Projection.Add { key = lane; column = "count"; delta = 1 } ])))
    Projection.empty (Log_refs.fold refs)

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
  let counts = expect_ok "initial lane_counts" (Cards_board.lane_counts ?where board) in
  check "the where clause let a done card into the count"
    (lane_of counts "done" = 0);
  check "the initial todo count is wrong" (lane_of counts "todo" = 2);
  check "the initial doing count is wrong" (lane_of counts "doing" = 1);
  (* Move card-1 from todo to doing (seq 5): the aggregate genuinely retracts
     todo via Projection.Subtract (2 -> 1) and increments doing via
     Projection.Add (1 -> 2). *)
  let _, moved =
    write "the lane move" board ~entity:"card-1"
      ~prev:(head_of board "card-1") ~schema_hash:h2 ~author:"cy"
      ~reason:"move-lane" ~tx:"tx-move"
      (card_v2 ~name:"First card" ~lane:"doing" ~priority:1 ~status:"open"
         ~email:"ana@example.com")
  in
  let after, trace =
    expect_ok "moved lane_counts" (Cards_board.lane_counts_ops ?where moved)
  in
  check "the retracted lane still counts the moved card" (lane_of after "todo" = 1);
  check "the target lane did not gain the moved card"
    (lane_of after "doing" = 2);
  check "the excluded lane was counted" (lane_of after "done" = 0);
  check "seq 5 did not emit Subtract on todo and Add on doing"
    (List.assoc_opt 5 trace
    = Some
        [
          Projection.Subtract { key = "todo"; column = "count"; delta = 1 };
          Projection.Add { key = "doing"; column = "count"; delta = 1 };
        ]);
  (* The folded aggregate equals a from-scratch count of the live heads:
     that equality is what makes Add/Subtract retractable. *)
  let fresh = fresh_lane_counts ?where moved in
  check "the folded count differs from a fresh count of the heads"
    (Projection.fold after = Projection.fold fresh);
  (* Also test moving into an empty lane (0 -> 1) and then ceasing to match
     where (status -> "done", retracting 1 -> 0 via Subtract) on a branch so
     seq 5 remains the head of [moved]. *)
  let _, in_review =
    write "move to review" moved ~entity:"card-1"
      ~prev:(head_of moved "card-1") ~schema_hash:h2 ~author:"cy"
      ~reason:"review" ~tx:"tx-review"
      (card_v2 ~name:"First card" ~lane:"review" ~priority:1 ~status:"open"
         ~email:"ana@example.com")
  in
  let review_counts, review_trace =
    expect_ok "review lane_counts" (Cards_board.lane_counts_ops ?where in_review)
  in
  check "moving into empty lane review did not increment 0 -> 1"
    (lane_of review_counts "review" = 1);
  check "moving out of doing did not retract 2 -> 1"
    (lane_of review_counts "doing" = 1);
  check "seq 6 did not retract doing via Subtract"
    (match List.assoc_opt 6 review_trace with
    | Some (Projection.Subtract { key = "doing"; column = "count"; delta = 1 } :: _) ->
        true
    | _ -> false);
  let _, finished =
    write "mark card-1 done" in_review ~entity:"card-1"
      ~prev:(head_of in_review "card-1") ~schema_hash:h2 ~author:"cy"
      ~reason:"finish" ~tx:"tx-finish"
      (card_v2 ~name:"First card" ~lane:"review" ~priority:1 ~status:"done"
         ~email:"ana@example.com")
  in
  let done_counts, done_trace =
    expect_ok "finished lane_counts" (Cards_board.lane_counts_ops ?where finished)
  in
  check "ceasing to match where did not retract review 1 -> 0"
    (lane_of done_counts "review" = 0);
  check "seq 7 did not emit Subtract when card-1 ceased matching where"
    (match List.assoc_opt 7 done_trace with
    | Some (Projection.Subtract { key = "review"; column = "count"; delta = 1 } :: _) ->
        true
    | _ -> false);
  check "retracted counts after leaving where differ from fresh heads"
    (Projection.fold done_counts = Projection.fold (fresh_lane_counts ?where finished));
  (moved, where)

(* --------------------------------------------------------------------- 9 *)

(* Build a priority projection by replaying commits at their own head/schema
   through the lens chain (never reading final heads). *)
let priority_projection ~weighted board =
  let version = Cards_board.latest_version board "card" in
  List.fold_left
    (fun table (_, (write : Log_ordering.write)) ->
      let entity = write.Log_ordering.entity in
      match
        expect_ok "priority decode"
          (Cards_board.decode_commit_as board ~schema_name:"card" ~version
             ~head:write.Log_ordering.head ~schema:write.Log_ordering.schema)
      with
      | `Other_schema | `Newer_version -> table
      | `Tombstone -> expect_ok "priority delete" (Cards_board.delete table entity)
      | `Doc (schema, document) ->
          let row =
            expect_ok "priority project_row"
              (Cards_board.project_row schema ~entity document)
          in
          let priority =
            match List.assoc_opt "priority" row with
            | Some (Projection.Int p) -> p
            | _ -> 0
          in
          let cells =
            if weighted then
              [
                ("entity", Projection.Text entity);
                ("priority", Projection.Int priority);
                ("weight", Projection.Int (priority * 10));
                ( "band",
                  Projection.Text (if priority <= 2 then "high" else "normal") );
              ]
            else
              [
                ("entity", Projection.Text entity);
                ("priority", Projection.Int priority);
                ("band", Projection.Text "tier-1");
              ]
          in
          expect_ok "priority upsert" (Cards_board.upsert table entity cells))
    Projection.empty (Cards_board.commits board)

let check_join board where =
  (* 9. a join view over two projections survives a rebuild-and-swap of
     either side, resolving both sides dynamically through one shared
     Rebuild.t registry. *)
  let cards_all = expect_ok "join cards_all" (Cards_board.cards board) in
  let cards_open = expect_ok "join cards_open" (Cards_board.cards ?where board) in
  let priority_v1 = priority_projection ~weighted:false board in
  let priority_v2 = priority_projection ~weighted:true board in
  let read_join reg =
    expect_ok "join_live"
      (Cards_board.join_live reg ~left:"cards" ~right:"priority")
  in
  (* Single shared Rebuild.t registry holding both "cards" and "priority". *)
  let reg = swap_in "cards initial" Rebuild.empty "cards" cards_all in
  let reg = swap_in "priority initial" reg "priority" priority_v1 in
  let initial = read_join reg in
  check "the initial join lost a row" (List.length initial = 4);
  List.iter
    (fun (_, row) ->
      check "the join dropped a left column" (List.mem_assoc "lane" row);
      check "the join dropped a right column" (List.mem_assoc "priority" row);
      check "the join has wrong initial priority band"
        (List.assoc_opt "band" row = Some (Projection.Text "tier-1"));
      check "the initial join unexpectedly has v2 weight"
        (not (List.mem_assoc "weight" row)))
    initial;
  (* Rebuild and swap the right side ("priority") to a DISTINCT new table. *)
  let right_in_flight =
    expect_rebuild "priority v2 begin_build"
      (Rebuild.begin_build reg "priority" priority_v2)
  in
  check "join saw priority_v2 before swap completed"
    (read_join right_in_flight = initial);
  let reg_after_right =
    expect_rebuild "priority v2 swap" (Rebuild.swap right_in_flight "priority")
  in
  let after_right = read_join reg_after_right in
  check "the join did not change after swapping priority to a distinct table"
    (after_right <> initial);
  check "the join lost a row after swapping priority"
    (List.length after_right = 4);
  (match List.assoc_opt "card-1" after_right with
  | None -> failf "card-1 missing from join after priority swap"
  | Some row ->
      check "join lost cards lane after priority swap"
        (List.assoc_opt "lane" row = Some (Projection.Text "doing"));
      check "join did not reflect new priority weight"
        (List.assoc_opt "weight" row = Some (Projection.Int 10));
      check "join did not reflect new priority band"
        (List.assoc_opt "band" row = Some (Projection.Text "high")));
  (match List.assoc_opt "card-4" after_right with
  | None -> failf "card-4 missing from join after priority swap"
  | Some row ->
      check "join did not reflect card-4 priority weight"
        (List.assoc_opt "weight" row = Some (Projection.Int 40));
      check "join did not reflect card-4 priority band"
        (List.assoc_opt "band" row = Some (Projection.Text "normal")));
  (* Rebuild and swap the left side ("cards") to a DISTINCT new table
     (cards_open, excluding done card-4) in the same shared registry. *)
  let left_in_flight =
    expect_rebuild "cards open begin_build"
      (Rebuild.begin_build reg_after_right "cards" cards_open)
  in
  check "join saw cards_open before swap completed"
    (read_join left_in_flight = after_right);
  let reg_after_left =
    expect_rebuild "cards open swap" (Rebuild.swap left_in_flight "cards")
  in
  let after_left = read_join reg_after_left in
  check "the join did not change after swapping cards to a distinct table"
    (after_left <> after_right);
  check "the join did not reflect swapped cards_open row count"
    (List.length after_left = 3);
  check "the join still includes done card-4 after swapping to cards_open"
    (List.assoc_opt "card-4" after_left = None);
  List.iter
    (fun (_, row) ->
      check "the join lost swapped priority weight after cards swap"
        (List.mem_assoc "weight" row);
      check "the join lost cards lane after cards swap"
        (List.mem_assoc "lane" row))
    after_left;
  check "registry lost previous priority table"
    (Rebuild.previous reg_after_left "priority" = Some priority_v1);
  check "registry lost previous cards table"
    (Rebuild.previous reg_after_left "cards" = Some cards_all)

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
  | Health.Unhealthy { seq; entity; error } ->
      check "the halt point is the wrong seq" (seq = 3);
      check "the halt point recorded the wrong entity" (entity = "card-3");
      check "the halt point lost the program's error"
        (error = "program refused commit 3")
  | Health.Healthy _ -> ());
  check "the halting projection kept rows past its halt point"
    (List.length (Projection.fold table) = 2);
  (* Crucially, at last_good = 2, card-1 must hold its seq-1 state
     (lane = "todo"), NEVER its future seq-5 state (lane = "doing")! *)
  (match Projection.get table "card-1" with
  | None -> failf "card-1 missing from halted projection table"
  | Some row ->
      check "halted projection leaked future seq-5 state into seq-1 card-1"
        (List.assoc_opt "lane" row = Some (Projection.Text "todo")));
  (* Another projection over the same log is unaffected and already sees
     seq 5's lane = "doing". *)
  let healthy_cards = expect_ok "unaffected cards" (Cards_board.cards board) in
  check "the other projection stopped too"
    (List.length (Projection.fold healthy_cards) = 4);
  (match Projection.get healthy_cards "card-1" with
  | None -> failf "card-1 missing from unaffected cards projection"
  | Some row ->
      check "the unaffected projection missed seq 5 lane move"
        (List.assoc_opt "lane" row = Some (Projection.Text "doing")));
  (* A fixed program rebuilds from seq 0 and passes the failing commit,
     reaching seq 5 where card-1 is now in lane = "doing". *)
  let fixed, health =
    Cards_board.replay board ~program:(Cards_board.card_program board)
  in
  check "the fixed projection is unhealthy" (Health.is_healthy health);
  check "the fixed rebuild did not reach the last seq"
    (Health.last_good health = 5);
  (match Projection.get fixed "card-1" with
  | None -> failf "card-1 missing from fixed rebuild"
  | Some row ->
      check "fixed rebuild did not apply seq 5 lane move"
        (List.assoc_opt "lane" row = Some (Projection.Text "doing")));
  check "the fixed rebuild differs from cards projection"
    (Projection.fold fixed = Projection.fold healthy_cards)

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
  (* Declarative projections naming a :personal field are refused by
     Cards_board via Personal.projectable. *)
  let bad_where =
    Declarative.Compare ("owner-email", Declarative.Eq, Declarative.Str "ana@example.com")
  in
  (match Cards_board.cards ~where:bad_where board with
  | Error (Cards_board.Personal_field "owner-email") -> ()
  | Ok _ -> failf "cards projection accepted a :personal field in where"
  | Error err ->
      failf "cards projection returned wrong error for :personal where: %s"
        (Cards_board.string_of_error err));
  (match Cards_board.lane_counts ~where:bad_where board with
  | Error (Cards_board.Personal_field "owner-email") -> ()
  | Ok _ -> failf "lane_counts accepted a :personal field in where"
  | Error err ->
      failf "lane_counts returned wrong error for :personal where: %s"
        (Cards_board.string_of_error err));
  (* No projection row carries the field, in any table, on any side. *)
  let cards_tbl = expect_ok "personal cards" (Cards_board.cards board) in
  let lane_tbl = expect_ok "personal lane_counts" (Cards_board.lane_counts board) in
  let prio_tbl = priority_projection ~weighted:true board in
  let join_tbl =
    expect_ok "personal join"
      (Cards_board.of_rows (Cards_board.join cards_tbl prio_tbl))
  in
  let live_dv =
    match Cards_board.live_default_view board "card" with
    | Some view -> view.table
    | None -> failf "missing live default view"; Projection.empty
  in
  let prev_dv =
    match Cards_board.previous_default_view board "card" with
    | Some view -> view.table
    | None -> failf "missing previous default view"; Projection.empty
  in
  List.iter
    (fun (label, table) ->
      List.iter
        (fun (_, row) ->
          check (label ^ " carries a :personal column")
            (not (List.mem_assoc "owner-email" row)))
        (Projection.fold table))
    [
      ("the cards projection", cards_tbl);
      ("the lane count", lane_tbl);
      ("the priority projection", prio_tbl);
      ("the join", join_tbl);
      ("the live v2 default view", live_dv);
      ("the previous v1 default view", prev_dv);
    ];
  (* Nor does a default view's column plan expose it, at v1 or v2. *)
  List.iter
    (fun (label, hash) ->
      let columns = expect_ok label (Cards_board.default_view board hash) in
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
  let v1_default_table = check_default_view_v1 board h1 in
  let h2, board = register "card v2" board card_v2_form in
  let board = check_lens board in
  check_default_view_v2 board h2 v1_default_table;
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
  (* Live default view tracks v2 writes while previous retains v1. *)
  (match Cards_board.live_default_view board "card" with
  | Some view ->
      check "v2 default view missed card-3/card-4 writes"
        (List.length (Projection.fold view.table) = 4)
  | None -> failf "live default view disappeared after v2 writes");
  ignore (check_rebuild_and_swap board);
  check_subscriber_resume board;
  let moved, where = check_declarative board h2 in
  check_heads_rebuilt moved;
  check_personal moved h1 h2;
  check_join moved where;
  check_failure moved;
  if !failures > 0 then begin
    Printf.printf "acceptance-m1: %d failure(s)\n" !failures;
    exit 1
  end;
  Printf.printf "acceptance-m1: ok\n"
