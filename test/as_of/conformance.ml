(* Independent conformance suite for Midden.As_of
   (spec.midden.borg.projections#projections/as-of). *)

open Midden

let failures = ref 0

let failf fmt =
  Printf.ksprintf
    (fun message ->
      incr failures;
      Printf.printf "as-of-conformance: FAIL %s\n" message)
    fmt

let commits = [ (3, "c"); (1, "a"); (2, "b"); (2, "b2") ]

let check_replay () =
  let actual = As_of.replay_through commits ~at_most:2 in
  if actual <> [ (1, "a"); (2, "b"); (2, "b2") ] then
    failf "replay_through did not filter, sort stably and keep duplicates";
  if As_of.replay_through commits ~at_most:0 <> [] then
    failf "replay_through did not refuse values above at_most";
  if As_of.replay_through [] ~at_most:10 <> [] then
    failf "replay_through of an empty log was not empty"

let check_latest () =
  if As_of.latest commits ~at_most:10 <> Some "c" then
    failf "latest did not take the greatest seq";
  if As_of.latest commits ~at_most:2 <> Some "b2" then
    failf "latest did not take the last pair of a duplicate-seq group";
  if As_of.latest commits ~at_most:1 <> Some "a" then
    failf "latest did not respect at_most";
  if As_of.latest commits ~at_most:0 <> None then
    failf "latest invented a value above at_most";
  if As_of.latest [] ~at_most:1 <> None then
    failf "latest of an empty log was not None"

let () =
  check_replay ();
  check_latest ();
  if !failures > 0 then begin
    Printf.printf "as_of-conformance: %d failure(s)\n" !failures;
    exit 1
  end;
  Printf.printf "as-of-conformance: ok\n"
