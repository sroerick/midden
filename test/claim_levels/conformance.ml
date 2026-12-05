(* Independent conformance suite for Midden.Claim_levels
   (spec.midden.borg.claims#claims/three-levels).

   Black-box: every case goes through the public surface
   ([identity]/[attest]/[verdict]/[level]/[as_verdict]/[strength]) and
   asserts error constructors, never message text. *)

open Midden

let failures = ref 0

let failf fmt =
  Printf.ksprintf
    (fun message ->
      incr failures;
      Printf.printf "claim-levels-conformance: FAIL %s\n" message)
    fmt

let error_tag = function
  | Claim_levels.Bad_identity _ -> "Bad_identity"
  | Claim_levels.Bad_checker _ -> "Bad_checker"
  | Claim_levels.Bad_result _ -> "Bad_result"
  | Claim_levels.Bad_input _ -> "Bad_input"
  | Claim_levels.Negative_step_count _ -> "Negative_step_count"
  | Claim_levels.Empty_field _ -> "Empty_field"
  | Claim_levels.Attested_not_verified -> "Attested_not_verified"
  | Claim_levels.Not_a_claim _ -> "Not_a_claim"

(* Every hash in this module is "sha256:" plus 64 lowercase hex digits. *)
let atom c = "sha256:" ^ String.make 64 c

let expect_ok label = function
  | Ok value -> value
  | Error error -> failf "%s was refused with %s" label (error_tag error); assert false

(* Level 1 is a hash and nothing else: no field can carry a statement, and
   the level spelling says it is not an attestation. *)
let check_identity () =
  let identity = expect_ok "a bare identity hash" (Claim_levels.identity (atom 'a')) in
  if identity.Claim_levels.hash <> String.make 64 'a' then
    failf "identity kept %S rather than the bare digest" identity.Claim_levels.hash;
  if Claim_levels.level (Claim_levels.Identity identity) <> Claim_levels.Level_identity
  then failf "an identity was not reported at level identity";
  (match Claim_levels.identity ("sha256:" ^ String.make 63 'a') with
  | Error (Claim_levels.Bad_identity _) -> ()
  | Error error -> failf "a short hash was refused with %s" (error_tag error)
  | Ok _ -> failf "a short hash was accepted");
  (match Claim_levels.identity ("sha256:" ^ String.make 64 'A') with
  | Error (Claim_levels.Bad_identity _) -> ()
  | Error error -> failf "an uppercase hash was refused with %s" (error_tag error)
  | Ok _ -> failf "an uppercase hash was accepted");
  match Claim_levels.as_verdict (Claim_levels.Identity identity) with
  | Error (Claim_levels.Not_a_claim Claim_levels.Level_identity) -> ()
  | Error error -> failf "an identity as verdict was refused with %s" (error_tag error)
  | Ok _ -> failf "an identity was presented as a verdict"

(* Level 2 carries the registration commit, every field required, and its
   strength is the signer's. *)
let attest ?(author = "roerick") ?(actor = "agent") ?(reason = "register")
    ?(tx = "tx-1") ?(at = "2026-12-02") ?(signer_kind = Claim_levels.Agent) () =
  Claim_levels.attest ~identity:(expect_ok "a bare identity hash" (Claim_levels.identity (atom 'b')))
    ~author ~actor ~reason ~tx ~at ~signer_kind

let check_attestation () =
  let attestation = expect_ok "a full attestation" (attest ()) in
  if attestation.Claim_levels.author <> "roerick" then
    failf "attestation lost its author";
  if Claim_levels.level (Claim_levels.Attestation attestation)
     <> Claim_levels.Level_attestation
  then failf "an attestation was not reported at level attestation";
  (match attest ~author:"" () with
  | Error (Claim_levels.Empty_field "author") -> ()
  | Error error -> failf "an empty author was refused with %s" (error_tag error)
  | Ok _ -> failf "an empty author was accepted");
  (match attest ~actor:"" () with
  | Error (Claim_levels.Empty_field "actor") -> ()
  | Error error -> failf "an empty actor was refused with %s" (error_tag error)
  | Ok _ -> failf "an empty actor was accepted");
  (match attest ~reason:"" () with
  | Error (Claim_levels.Empty_field "reason") -> ()
  | Error error -> failf "an empty reason was refused with %s" (error_tag error)
  | Ok _ -> failf "an empty reason was accepted");
  (match attest ~tx:"" () with
  | Error (Claim_levels.Empty_field "tx") -> ()
  | Error error -> failf "an empty tx was refused with %s" (error_tag error)
  | Ok _ -> failf "an empty tx was accepted");
  (match attest ~at:"" () with
  | Error (Claim_levels.Empty_field "at") -> ()
  | Error error -> failf "an empty at was refused with %s" (error_tag error)
  | Ok _ -> failf "an empty at was accepted")

(* The strength ordering is explicit and total, strongest first. *)
let check_strength () =
  let open Claim_levels in
  if not (outranks Human Review) then failf "Human does not outrank Review";
  if not (outranks Review Agent) then failf "Review does not outrank Agent";
  if not (outranks Human Agent) then failf "Human does not outrank Agent";
  if outranks Agent Human then failf "Agent outranks Human";
  if outranks Review Human then failf "Review outranks Human";
  if compare_strength Human Human <> 0 then failf "Human does not tie with Human";
  if compare_strength Human Agent <= 0 then failf "Human did not compare > Agent";
  if compare_strength Agent Human >= 0 then failf "Agent did not compare < Human";
  if strength Human <= strength Review || strength Review <= strength Agent then
    failf "the strength numbers are not strictly ordered"

(* Level 3 is a checker result: pinned checker, hashed inputs, result hash
   and a non-negative step count. *)
let verdict ?(checker = atom 'c') ?(inputs = [ atom 'd'; atom 'e' ])
    ?(result = atom 'f') ?(step_count = 41) () =
  Claim_levels.verdict ~checker ~inputs ~result ~step_count

let check_verdict () =
  let checked = expect_ok "a full verdict" (verdict ()) in
  if checked.Claim_levels.checker_hash <> String.make 64 'c' then
    failf "verdict kept %S rather than the bare checker digest"
      checked.Claim_levels.checker_hash;
  if checked.Claim_levels.result_hash <> String.make 64 'f' then
    failf "verdict kept %S rather than the bare result digest"
      checked.Claim_levels.result_hash;
  let expected_inputs = [ String.make 64 'd'; String.make 64 'e' ] in
  if checked.Claim_levels.inputs <> expected_inputs then
    failf "verdict inputs did not normalize to bare digests in order";
  if checked.Claim_levels.step_count <> 41 then
    failf "verdict lost its step count";
  let zero_steps = expect_ok "zero-step verdict" (verdict ~step_count:0 ()) in
  if zero_steps.Claim_levels.step_count <> 0 then
    failf "zero-step verdict lost step_count = 0";
  if Claim_levels.level (Claim_levels.Verdict checked) <> Claim_levels.Level_verdict
  then failf "a verdict was not reported at level verdict";
  (match verdict ~step_count:(-1) () with
  | Error (Claim_levels.Negative_step_count _) -> ()
  | Error error -> failf "a negative step count was refused with %s" (error_tag error)
  | Ok _ -> failf "a negative step count was accepted");
  (match verdict ~checker:"sha256:nothex" () with
  | Error (Claim_levels.Bad_checker _) -> ()
  | Error error -> failf "a bad checker was refused with %s" (error_tag error)
  | Ok _ -> failf "a bad checker was accepted");
  (match verdict ~result:"deadbeef" () with
  | Error (Claim_levels.Bad_result _) -> ()
  | Error error -> failf "a bad result hash was refused with %s" (error_tag error)
  | Ok _ -> failf "a bad result hash was accepted");
  match verdict ~inputs:[ atom 'd'; "nope" ] () with
  | Error (Claim_levels.Bad_input _) -> ()
  | Error error -> failf "a bad input hash was refused with %s" (error_tag error)
  | Ok _ -> failf "a bad input hash was accepted"

(* The rule the levels exist to state: never present a level-2 fact as a
   level-3 one, however strong the signer. *)
let check_no_promotion () =
  List.iter
    (fun signer_kind ->
      let attestation = expect_ok "a full attestation" (attest ~signer_kind ()) in
      (match Claim_levels.as_verdict (Claim_levels.Attestation attestation) with
      | Error Claim_levels.Attested_not_verified -> ()
      | Error error ->
          failf "a %s attestation as verdict was refused with %s"
            (Claim_levels.spelling Claim_levels.Level_attestation)
            (error_tag error)
      | Ok _ -> failf "an attestation was presented as a verdict");
      match Claim_levels.attestation_as_verdict attestation with
      | Error Claim_levels.Attested_not_verified -> ()
      | Error error ->
          failf "attestation_as_verdict was refused with %s" (error_tag error)
      | Ok _ -> failf "attestation_as_verdict promoted an attestation")
    [ Claim_levels.Human; Claim_levels.Review; Claim_levels.Agent ];
  let checked = expect_ok "a full verdict" (verdict ()) in
  match Claim_levels.as_verdict (Claim_levels.Verdict checked) with
  | Ok returned when returned = checked -> ()
  | Ok _ -> failf "as_verdict returned a different verdict"
  | Error error -> failf "a verdict was refused with %s" (error_tag error)

let check_level_spellings () =
  let levels =
    [ Claim_levels.Level_identity; Claim_levels.Level_attestation; Claim_levels.Level_verdict ]
  in
  let spellings = List.map Claim_levels.spelling levels in
  if List.sort_uniq String.compare spellings <> List.sort String.compare spellings
  then failf "two levels share a spelling";
  if spellings <> [ "identity"; "attestation"; "verdict" ] then
    failf "levels spell as [%s]" (String.concat "; " spellings)

let () =
  check_identity ();
  check_attestation ();
  check_strength ();
  check_verdict ();
  check_no_promotion ();
  check_level_spellings ();
  if !failures > 0 then begin
    Printf.printf "claim-levels-conformance: %d failure(s)\n" !failures;
    exit 1
  end;
  Printf.printf "claim-levels-conformance: ok\n"
