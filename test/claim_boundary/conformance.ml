(* Independent conformance suite for Midden.Claim_boundary
   (spec.midden.borg.claims#claims/boundary).

   Black-box: every case goes through the public surface
   ([policy]/[set_policy]/[status]/[accepts_verdicts]/[register]/[find]/
   [claims]/[claim_paths]). It asserts error constructors, never message
   text, and it asserts what a deployment without tuna can and cannot say:
   identity and attestation, no verdicts. *)

open Midden

let failures = ref 0

let failf fmt =
  Printf.ksprintf
    (fun message ->
      incr failures;
      Printf.printf "claim-boundary-conformance: FAIL %s\n" message)
    fmt

let error_tag = function
  | Claim_boundary.Empty_schema _ -> "Empty_schema"
  | Claim_boundary.Duplicate_schema _ -> "Duplicate_schema"
  | Claim_boundary.Empty_claim_path _ -> "Empty_claim_path"
  | Claim_boundary.Missing_well_formed _ -> "Missing_well_formed"
  | Claim_boundary.Missing_lens _ -> "Missing_lens"
  | Claim_boundary.Agent_lens_not_total _ -> "Agent_lens_not_total"

let expect_refused label expected_tag = function
  | Ok _ -> failf "%s was accepted" label
  | Error error ->
      let actual = error_tag error in
      if actual <> expected_tag then
        failf "%s was refused with %s, expected %s" label actual expected_tag

(* Claim paths are opaque: nothing here parses them, they are just strings a
   tuna deployment would mint. *)
let well_formed = { Claim_boundary.kind = Verdict_kinds.Well_formed;
                    path = "u.roerick.claim.20261202.schema.card.1" }

let lens_total = { Claim_boundary.kind = Verdict_kinds.Lens_total;
                   path = "u.roerick.claim.20261202.lens.card.1-2" }

let lens_sampled = { Claim_boundary.kind = Verdict_kinds.Lens_sampled;
                     path = "u.agent.claim.20261202.lens.card.1-2" }

let projection = { Claim_boundary.kind = Verdict_kinds.Projection;
                   path = "u.roerick.claim.20261202.projection.card.7" }

let first ?(author = Evaluators.System) ?(cited = [ well_formed ]) () =
  { Claim_boundary.schema = "sha256:card-1"; author; predecessor = None; cited }

let second ?(author = Evaluators.System) ?(cited = [ well_formed; lens_total ]) () =
  { Claim_boundary.schema = "sha256:card-2"; author;
    predecessor = Some "sha256:card-1"; cited }

(* The policy is the deployment's choice and the status says which level the
   deployment can honestly claim. *)
let check_policy_and_status () =
  let off = Claim_boundary.empty in
  if Claim_boundary.policy off <> Claim_boundary.Off then
    failf "a fresh boundary is not off";
  if Claim_boundary.status off <> Claim_boundary.Level_1_2 then
    failf "policy off does not report level 1-2";
  if Claim_boundary.accepts_verdicts off then
    failf "policy off accepts verdicts";
  let on = Claim_boundary.set_policy off Claim_boundary.Enforce_r1_r2 in
  if Claim_boundary.policy on <> Claim_boundary.Enforce_r1_r2 then
    failf "the policy did not turn on";
  if Claim_boundary.status on <> Claim_boundary.Level_1_2_3 then
    failf "policy on does not report level 1-2-3";
  if not (Claim_boundary.accepts_verdicts on) then
    failf "policy on refuses verdicts";
  if not (String.equal (Claim_boundary.string_of_status Claim_boundary.Level_1_2)
            "level-1-2")
  then failf "the level-1-2 status has the wrong spelling";
  if not (String.equal (Claim_boundary.string_of_policy Claim_boundary.Off) "off")
  then failf "the off policy has the wrong spelling";
  if not
       (String.equal
          (Claim_boundary.string_of_policy Claim_boundary.Enforce_r1_r2)
          "enforce-r1-r2")
  then failf "the enforce-r1-r2 policy has the wrong spelling";
  let on =
    Claim_boundary.set_policy Claim_boundary.empty Claim_boundary.Enforce_r1_r2
  in
  if Claim_boundary.status on <> Claim_boundary.Level_1_2_3 then
    failf "enabling policy did not switch status to Level_1_2_3";
  if not (Claim_boundary.accepts_verdicts on) then
    failf "enabling policy did not enable accepts_verdicts";
  if not
       (String.equal
          (Claim_boundary.string_of_status Claim_boundary.Level_1_2_3)
          "level-1-2-3")
  then failf "the level-1-2-3 status has the wrong spelling";
  let back_off = Claim_boundary.set_policy on Claim_boundary.Off in
  if Claim_boundary.policy back_off <> Claim_boundary.Off then
    failf "toggling policy back to Off did not update policy";
  if Claim_boundary.status back_off <> Claim_boundary.Level_1_2 then
    failf "toggling policy back to Off did not restore Level_1_2"

(* With the policy off the core records the paths beside the ref as given:
   no rule is enforced, and nothing is minted. *)
let check_off_records_neutral () =
  let off = Claim_boundary.empty in
  (match
     Claim_boundary.register off
       { Claim_boundary.schema = "sha256:card-bare"; author = Evaluators.System;
         predecessor = None; cited = [] }
   with
  | Error error ->
      failf "policy off refused a claim-less version with %s" (error_tag error)
  | Ok t ->
      if Claim_boundary.claims t "sha256:card-bare" <> [] then
        failf "claim-less registration stored unexpected claims";
      if Claim_boundary.claim_paths t "sha256:card-bare" <> [] then
        failf "claim-less registration stored unexpected paths";
      if Claim_boundary.status t <> Claim_boundary.Level_1_2 then
        failf "claim-less registration turned verdicts on");
  (match Claim_boundary.register off (second ~cited:[ projection ] ()) with
  | Error error ->
      failf "policy off refused a projection-only version with %s" (error_tag error)
  | Ok t ->
      (match Claim_boundary.find t "sha256:card-2" with
      | None -> failf "the registration was not recorded"
      | Some registration ->
          if registration.Claim_boundary.author <> Evaluators.System then
            failf "the registration lost its author";
          if registration.Claim_boundary.predecessor <> Some "sha256:card-1" then
            failf "the registration lost its predecessor");
      if Claim_boundary.claims t "sha256:card-2" <> [ projection ] then
        failf "the recorded claims list did not match the cited list";
      if Claim_boundary.claim_paths t "sha256:card-2"
         <> [ projection.Claim_boundary.path ]
      then failf "the recorded paths are not the ones given";
      if Claim_boundary.status t <> Claim_boundary.Level_1_2 then
        failf "recording paths turned verdicts on";
      let toggled =
        Claim_boundary.set_policy
          (Claim_boundary.set_policy t Claim_boundary.Enforce_r1_r2)
          Claim_boundary.Off
      in
      if Claim_boundary.claim_paths toggled "sha256:card-2"
         <> [ projection.Claim_boundary.path ]
      then failf "toggling policy lost existing registrations");
  if Claim_boundary.find off "sha256:absent" <> None then
    failf "an unknown ref returned Some from find";
  if Claim_boundary.claims off "sha256:absent" <> [] then
    failf "an unknown ref has claims";
  if Claim_boundary.claim_paths off "sha256:absent" <> [] then
    failf "an unknown ref has claim_paths"

(* R1: every version ships with WELL-FORMED; every version after the first
   ships with a lens claim from its predecessor. *)
let check_r1 () =
  let on = Claim_boundary.set_policy Claim_boundary.empty
      Claim_boundary.Enforce_r1_r2 in
  (match Claim_boundary.register on (first ()) with
  | Ok t ->
      if Claim_boundary.claims t "sha256:card-1" <> [ well_formed ] then
        failf "R1 accepted first version did not store its cited claims";
      if Claim_boundary.status t <> Claim_boundary.Level_1_2_3 then
        failf "R1 registration lost Level_1_2_3 status"
  | Error error -> failf "a WELL-FORMED first version was refused with %s"
      (error_tag error));
  expect_refused "policy on: a version with no claims" "Missing_well_formed"
    (Claim_boundary.register on
       { Claim_boundary.schema = "sha256:card-0"; author = Evaluators.System;
         predecessor = None; cited = [] });
  expect_refused "policy on: a first version citing only a lens claim"
    "Missing_well_formed"
    (Claim_boundary.register on
       { Claim_boundary.schema = "sha256:card-0"; author = Evaluators.System;
         predecessor = None; cited = [ lens_total ] });
  expect_refused "policy on: a second version with WELL-FORMED but no lens claim"
    "Missing_lens"
    (Claim_boundary.register on (second ~cited:[ well_formed ] ()));
  expect_refused "policy on: a second version citing only PROJECTION"
    "Missing_well_formed"
    (Claim_boundary.register on (second ~cited:[ projection ] ()));
  (match Claim_boundary.register on (second ~cited:[ well_formed; lens_sampled ] ()) with
  | Ok t ->
      if Claim_boundary.claim_paths t "sha256:card-2"
         <> [ well_formed.path; lens_sampled.path ]
      then failf "R1 human LENS-SAMPLED did not preserve ordered paths"
  | Error error ->
      failf "a human LENS-SAMPLED transition was refused with %s"
        (error_tag error));
  (match Claim_boundary.register on (second ~cited:[ well_formed; lens_total ] ()) with
  | Ok t ->
      if Claim_boundary.claims t "sha256:card-2" <> [ well_formed; lens_total ] then
        failf "R1 LENS-TOTAL did not preserve ordered claims"
  | Error error ->
      failf "a LENS-TOTAL transition was refused with %s" (error_tag error))

(* R2: an agent-registered version requires LENS-TOTAL; a program lens from an
   agent stays pending until a human or review identity accepts it. *)
let check_r2 () =
  let on = Claim_boundary.set_policy Claim_boundary.empty
      Claim_boundary.Enforce_r1_r2 in
  expect_refused "policy on: an agent version with a LENS-SAMPLED claim"
    "Agent_lens_not_total"
    (Claim_boundary.register on
       (second ~author:Evaluators.Agent
          ~cited:[ well_formed; lens_sampled ] ()));
  (match
     Claim_boundary.register on
       (second ~author:Evaluators.Agent ~cited:[ well_formed; lens_total ] ())
   with
  | Ok t ->
      if Claim_boundary.claims t "sha256:card-2" <> [ well_formed; lens_total ] then
        failf "R2 agent LENS-TOTAL did not store claims"
  | Error error ->
      failf "an agent LENS-TOTAL version was refused with %s" (error_tag error));
  (* The first version has no predecessor, so R2 has no transition to judge. *)
  (match
     Claim_boundary.register on
       { Claim_boundary.schema = "sha256:agent-1"; author = Evaluators.Agent;
         predecessor = None; cited = [ well_formed ] }
   with
  | Ok t ->
      if Claim_boundary.find t "sha256:agent-1" = None then
        failf "R2 agent first version was not stored"
  | Error error ->
      failf "an agent first version was refused with %s" (error_tag error));
  (* With the policy off the same claim is simply recorded: an agent's level-2
     fact, presented as level 2. *)
  (match
     Claim_boundary.register Claim_boundary.empty
       (second ~author:Evaluators.Agent
          ~cited:[ well_formed; lens_sampled ] ())
   with
  | Ok t ->
      if Claim_boundary.claim_paths t "sha256:card-2"
         <> [ well_formed.path; lens_sampled.path ]
      then failf "policy off reordered or dropped the agent's paths"
  | Error error ->
      failf "policy off refused an agent LENS-SAMPLED claim with %s"
        (error_tag error))

(* A ref is an identity: registering it twice is refused, and the second
   registration leaves the first one's claims alone. *)
let check_identity () =
  let off = Claim_boundary.empty in
  expect_refused "an empty schema ref" "Empty_schema"
    (Claim_boundary.register off
       { Claim_boundary.schema = ""; author = Evaluators.System;
         predecessor = None; cited = [ well_formed ] });
  expect_refused "an empty claim path" "Empty_claim_path"
    (Claim_boundary.register off
       (first ~cited:[ { well_formed with Claim_boundary.path = "" } ] ()));
  let on =
    Claim_boundary.set_policy off Claim_boundary.Enforce_r1_r2
  in
  (match
     Claim_boundary.register on
       (first ~cited:[ { well_formed with Claim_boundary.path = "" } ] ())
   with
  | Error (Claim_boundary.Empty_claim_path Verdict_kinds.Well_formed) -> ()
  | Error error ->
      failf "policy on: empty claim path returned unexpected %s" (error_tag error)
  | Ok _ -> failf "policy on: empty claim path was accepted");
  (match Claim_boundary.register off (first ()) with
  | Error error -> failf "a first registration was refused with %s"
      (error_tag error)
  | Ok t ->
      expect_refused "a duplicate schema ref" "Duplicate_schema"
        (Claim_boundary.register t (first ~cited:[ lens_sampled ] ()));
      if Claim_boundary.claim_paths t "sha256:card-1"
         <> [ well_formed.path ]
      then failf "a refused duplicate changed the stored claims")

let () =
  check_policy_and_status ();
  check_off_records_neutral ();
  check_r1 ();
  check_r2 ();
  check_identity ();
  if !failures > 0 then begin
    Printf.printf "claim-boundary-conformance: %d failure(s)\n" !failures;
    exit 1
  end;
  Printf.printf "claim-boundary-conformance: ok\n"
