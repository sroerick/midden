(* Independent conformance suite for Midden.Subscriptions
   (spec.midden.borg.projections#projections/subscriptions). *)

open Midden

let failures = ref 0

let failf fmt =
  Printf.ksprintf
    (fun message ->
      incr failures;
      Printf.printf "subscriptions-conformance: FAIL %s\n" message)
    fmt

let commits =
  [ (12, "lane", "l12"); (10, "card", "c10"); (11, "card", "c11");
    (13, "lane", "l13") ]

let error_tag = function
  | Subscriptions.Duplicate_cursor _ -> "Duplicate_cursor"
  | Subscriptions.Unknown_cursor _ -> "Unknown_cursor"
  | Subscriptions.Stale_ack _ -> "Stale_ack"

let expect_ok label = function
  | Ok value -> value
  | Error error ->
      failf "%s was refused with %s" label (error_tag error);
      Subscriptions.empty

let check_subscribe () =
  let t = expect_ok "subscribe" (Subscriptions.subscribe Subscriptions.empty ~name:"page" ~after:10 ~schemas:[]) in
  (match
     Subscriptions.subscribe t ~name:"page" ~after:0 ~schemas:[]
   with
  | Error (Subscriptions.Duplicate_cursor "page") -> ()
  | Error error -> failf "a duplicate subscribe failed with %s" (error_tag error)
  | Ok _ -> failf "a duplicate subscribe was accepted");
  match Subscriptions.cursor_of t "page" with
  | Some { Subscriptions.name = "page"; after = 10; schemas = [] } -> ()
  | _ -> failf "cursor_of did not return the subscribed cursor";
  if Subscriptions.cursor_of t "missing" <> None then
    failf "cursor_of invented an unknown cursor"

let check_pending () =
  let all = expect_ok "the all-schema cursor" (Subscriptions.subscribe Subscriptions.empty ~name:"all" ~after:10 ~schemas:[]) in
  if Subscriptions.pending all ~name:"all" commits
     <> [ (11, "card", "c11"); (12, "lane", "l12"); (13, "lane", "l13") ]
  then failf "pending did not filter by seq and sort ascending";
  let lanes = expect_ok "the lane cursor" (Subscriptions.subscribe Subscriptions.empty ~name:"lanes" ~after:10 ~schemas:[ "lane" ]) in
  if Subscriptions.pending lanes ~name:"lanes" commits
     <> [ (12, "lane", "l12"); (13, "lane", "l13") ]
  then failf "pending did not filter by schema";
  if Subscriptions.pending lanes ~name:"missing" commits <> [] then
    failf "pending for an unknown cursor was not empty";
  if Subscriptions.pending all ~name:"all" [] <> [] then
    failf "pending of an empty commit list was not empty"

let check_ack () =
  let t = expect_ok "the ack cursor" (Subscriptions.subscribe Subscriptions.empty ~name:"page" ~after:10 ~schemas:[]) in
  (match Subscriptions.ack t ~name:"missing" ~seq:11 with
  | Error (Subscriptions.Unknown_cursor "missing") -> ()
  | Error error -> failf "acking an unknown cursor failed with %s" (error_tag error)
  | Ok _ -> failf "acking an unknown cursor was accepted");
  List.iter
    (fun seq ->
      match Subscriptions.ack t ~name:"page" ~seq with
      | Error (Subscriptions.Stale_ack { name = "page"; have = 10; got }) when got = seq -> ()
      | Error error -> failf "acking %d failed with %s" seq (error_tag error)
      | Ok _ -> failf "acking %d did not move the cursor forward" seq)
    [ 10; 9; 0 ];
  let t = expect_ok "the forward ack" (Subscriptions.ack t ~name:"page" ~seq:13) in
  match Subscriptions.cursor_of t "page" with
  | Some { Subscriptions.after = 13; _ } -> ()
  | _ -> failf "ack did not advance the cursor"

let () =
  check_subscribe ();
  check_pending ();
  check_ack ();
  if !failures > 0 then begin
    Printf.printf "subscriptions-conformance: %d failure(s)\n" !failures;
    exit 1
  end;
  Printf.printf "subscriptions-conformance: ok\n"
