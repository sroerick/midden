(* Independent conformance suite for Midden.Read_your_writes
   (spec.midden.borg.projections#projections/read-your-writes). *)

open Midden

let failures = ref 0

let failf fmt =
  Printf.ksprintf
    (fun message ->
      incr failures;
      Printf.printf "read-your-writes-conformance: FAIL %s\n" message)
    fmt

let expect label expected actual =
  if actual <> expected then failf "%s returned the wrong state" label

let check_matrix () =
  expect "a fresh cursor"
    Read_your_writes.Fresh
    (Read_your_writes.decide ~cursor:5 ~at_least:5 ~unhealthy:None
       ~timed_out:false);
  expect "a fresh cursor after timeout"
    Read_your_writes.Fresh
    (Read_your_writes.decide ~cursor:6 ~at_least:5 ~unhealthy:None
       ~timed_out:true);
  expect "a lagging cursor"
    Read_your_writes.Wait
    (Read_your_writes.decide ~cursor:4 ~at_least:5 ~unhealthy:None
       ~timed_out:false);
  expect "a lagging cursor after timeout"
    Read_your_writes.Stale
    (Read_your_writes.decide ~cursor:4 ~at_least:5 ~unhealthy:None
       ~timed_out:true)

let check_unhealthy () =
  expect "an unhealthy read at the halt"
    (Read_your_writes.Unhealthy 5)
    (Read_your_writes.decide ~cursor:4 ~at_least:5 ~unhealthy:(Some 5)
       ~timed_out:false);
  expect "an unhealthy read after the halt"
    (Read_your_writes.Unhealthy 5)
    (Read_your_writes.decide ~cursor:4 ~at_least:9 ~unhealthy:(Some 5)
       ~timed_out:true);
  expect "an unhealthy read already covered"
    Read_your_writes.Fresh
    (Read_your_writes.decide ~cursor:4 ~at_least:4 ~unhealthy:(Some 5)
       ~timed_out:false);
  (* Unhealthy wins over Fresh when the read asks for the failed commit. *)
  expect "unhealthy before fresh"
    (Read_your_writes.Unhealthy 5)
    (Read_your_writes.decide ~cursor:9 ~at_least:5 ~unhealthy:(Some 5)
       ~timed_out:false)

let () =
  check_matrix ();
  check_unhealthy ();
  if !failures > 0 then begin
    Printf.printf "read-your-writes-conformance: %d failure(s)\n" !failures;
    exit 1
  end;
  Printf.printf "read-your-writes-conformance: ok\n"
