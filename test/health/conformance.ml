(* Independent conformance suite for Midden.Health
   (spec.midden.borg.projections#projections/failure). *)

open Midden

let failures = ref 0

let failf fmt =
  Printf.ksprintf
    (fun message ->
      incr failures;
      Printf.printf "health-conformance: FAIL %s\n" message)
    fmt

let check_healthy () =
  let state = Health.healthy 0 in
  if not (Health.is_healthy state) then failf "healthy 0 is not healthy";
  if Health.last_good state <> 0 then failf "healthy 0 has a nonzero last_good";
  if Health.string_of state <> "healthy through seq 0" then
    failf "healthy 0 rendered an unexpected diagnostic";
  let state = Health.healthy 7 in
  if Health.last_good state <> 7 then failf "healthy 7 has the wrong last_good"

let check_failure () =
  let failed =
    Health.fail (Health.healthy 4) ~seq:5 ~entity:"card"
      ~error:"program refused"
  in
  if Health.is_healthy failed then failf "a failure left the projection healthy";
  if Health.last_good failed <> 4 then
    failf "a failure at seq 5 has last_good %d" (Health.last_good failed);
  if Health.string_of failed <> "unhealthy at seq 5 for card: program refused"
  then failf "the unhealthy diagnostic is wrong";
  let later =
    Health.fail failed ~seq:6 ~entity:"other" ~error:"later error"
  in
  if later <> failed then failf "a second failure replaced the halt point";
  let earlier =
    Health.fail (Health.healthy 7) ~seq:7 ~entity:"card" ~error:"ignored"
  in
  if earlier <> Health.healthy 7 then
    failf "a failure at the healthy cursor was not ignored";
  let old =
    Health.fail (Health.healthy 7) ~seq:3 ~entity:"card" ~error:"ignored"
  in
  if old <> Health.healthy 7 then
    failf "a failure behind the healthy cursor was not ignored"

let () =
  check_healthy ();
  check_failure ();
  if !failures > 0 then begin
    Printf.printf "health-conformance: %d failure(s)\n" !failures;
    exit 1
  end;
  Printf.printf "health-conformance: ok\n"
