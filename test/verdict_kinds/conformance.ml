(* Independent conformance suite for Midden.Verdict_kinds
   (spec.midden.borg.claims#claims/verdict-kinds-tests).

   Black-box: every case goes through the public vocabulary
   ([spelling]/[of_string]/[inputs]/[covers_all_documents]/[cadence]/
   [earned_lens_kind]/[make]/[check_lens_kind]/[check_prerequisite]). It
   asserts error constructors, never message text. *)

open Midden

let failures = ref 0

let failf fmt =
  Printf.ksprintf
    (fun message ->
      incr failures;
      Printf.printf "verdict-kinds-conformance: FAIL %s\n" message)
    fmt

let error_tag = function
  | Verdict_kinds.Bad_checker _ -> "Bad_checker"
  | Verdict_kinds.Cited_inputs _ -> "Cited_inputs"
  | Verdict_kinds.Program_lens_total -> "Program_lens_total"
  | Verdict_kinds.Not_a_lens_claim _ -> "Not_a_lens_claim"
  | Verdict_kinds.Missing_well_formed -> "Missing_well_formed"

(* A checker is a pinned program: "sha256:" and 64 lowercase hex digits. *)
let checker = "sha256:" ^ String.make 64 'a'

let expect_refused label expected_tag = function
  | Ok _ -> failf "%s was accepted" label
  | Error error ->
      let actual = error_tag error in
      if actual <> expected_tag then
        failf "%s was refused with %s, expected %s" label actual expected_tag

(* The five kinds, their spellings, and the round trip through of_string. *)
let check_vocabulary () =
  if List.length Verdict_kinds.all <> 5 then
    failf "all lists %d kinds, expected 5" (List.length Verdict_kinds.all);
  List.iter
    (fun kind ->
      let spelled = Verdict_kinds.spelling kind in
      match Verdict_kinds.of_string spelled with
      | Some parsed when parsed = kind -> ()
      | Some _ -> failf "%S parsed to a different kind" spelled
      | None -> failf "%S did not parse" spelled)
    Verdict_kinds.all;
  if Verdict_kinds.of_string "verified" <> None then
    failf "an unknown spelling parsed as a kind"

(* Each kind declares the inputs its checker is handed. *)
let check_inputs () =
  let expected kind inputs =
    if Verdict_kinds.inputs kind <> inputs then
      failf "%s declares %d input(s), expected %d"
        (Verdict_kinds.spelling kind)
        (List.length (Verdict_kinds.inputs kind))
        (List.length inputs)
  in
  expected Verdict_kinds.Well_formed [ Verdict_kinds.Schema_value ];
  expected Verdict_kinds.Lens_total
    [ Verdict_kinds.Schema_value; Verdict_kinds.Schema_value;
      Verdict_kinds.From_steps ];
  expected Verdict_kinds.Lens_sampled
    [ Verdict_kinds.Schema_value; Verdict_kinds.Schema_value;
      Verdict_kinds.Program_lens; Verdict_kinds.Corpus ];
  expected Verdict_kinds.Conforms
    [ Verdict_kinds.Schema_value; Verdict_kinds.Document ];
  expected Verdict_kinds.Projection
    [ Verdict_kinds.Projection_program; Verdict_kinds.Log_prefix ]

(* Only the structural lens covers all documents; only LENS-SAMPLED says it
   covers a sample; only the registration claims ship with a version. *)
let check_coverage_and_cadence () =
  List.iter
    (fun kind ->
      let covers = Verdict_kinds.covers_all_documents kind in
      if covers && kind <> Verdict_kinds.Lens_total then
        failf "%s claims all documents" (Verdict_kinds.spelling kind);
      let sampled = Verdict_kinds.sampled kind in
      if sampled && kind <> Verdict_kinds.Lens_sampled then
        failf "%s claims to be sampled" (Verdict_kinds.spelling kind))
    Verdict_kinds.all;
  if not (Verdict_kinds.sampled Verdict_kinds.Lens_sampled) then
    failf "LENS-SAMPLED does not say it covers a sample";
  if not (Verdict_kinds.covers_all_documents Verdict_kinds.Lens_total) then
    failf "LENS-TOTAL does not cover all documents";
  List.iter
    (fun kind ->
      let at_registration =
        Verdict_kinds.cadence kind = Verdict_kinds.At_registration
      in
      let on_demand = Verdict_kinds.cadence kind = Verdict_kinds.On_demand in
      if at_registration = on_demand then
        failf "%s has no single cadence" (Verdict_kinds.spelling kind);
      match kind with
      | Verdict_kinds.Well_formed | Verdict_kinds.Lens_total
      | Verdict_kinds.Lens_sampled ->
          if not at_registration then
            failf "%s is not minted at registration"
              (Verdict_kinds.spelling kind)
      | Verdict_kinds.Conforms | Verdict_kinds.Projection ->
          if not on_demand then
            failf "%s is not minted on demand" (Verdict_kinds.spelling kind))
    Verdict_kinds.all

(* A program lens never earns LENS-TOTAL (practice R2); built-in steps do. *)
let check_lens_evidence () =
  if Verdict_kinds.earned_lens_kind Verdict_kinds.Builtin_steps
     <> Verdict_kinds.Lens_total
  then failf "built-in steps do not earn LENS-TOTAL";
  if Verdict_kinds.earned_lens_kind Verdict_kinds.Program
     <> Verdict_kinds.Lens_sampled
  then failf "a program lens does not earn LENS-SAMPLED";
  (match Verdict_kinds.check_lens_kind Verdict_kinds.Program Verdict_kinds.Lens_total with
  | Error Verdict_kinds.Program_lens_total -> ()
  | Error error ->
      failf "a program lens TOTAL claim was refused with %s, expected Program_lens_total"
        (error_tag error)
  | Ok () -> failf "a program lens earned LENS-TOTAL");
  (match Verdict_kinds.check_lens_kind Verdict_kinds.Program Verdict_kinds.Lens_sampled with
  | Ok () -> ()
  | Error error ->
      failf "a program lens SAMPLED claim was refused with %s" (error_tag error));
  (match Verdict_kinds.check_lens_kind Verdict_kinds.Builtin_steps Verdict_kinds.Lens_total with
  | Ok () -> ()
  | Error error ->
      failf "a built-in lens TOTAL claim was refused with %s" (error_tag error));
  (match Verdict_kinds.check_lens_kind Verdict_kinds.Builtin_steps Verdict_kinds.Well_formed with
  | Error (Verdict_kinds.Not_a_lens_claim Verdict_kinds.Well_formed) -> ()
  | Error error ->
      failf "WELL-FORMED as a lens claim was refused with %s, expected Not_a_lens_claim"
        (error_tag error)
  | Ok () -> failf "WELL-FORMED was accepted as a lens claim")

(* A claim carries the bare checker digest and one hash per declared input. *)
let check_make () =
  (match
     Verdict_kinds.make ~kind:Verdict_kinds.Well_formed ~checker
       ~cited:[ "u.alice.claim.c.schema" ]
   with
  | Error error ->
      failf "a WELL-FORMED claim was refused with %s" (error_tag error)
  | Ok claim ->
      if claim.Verdict_kinds.kind <> Verdict_kinds.Well_formed then
        failf "the claim lost its kind";
      if not (String.equal claim.Verdict_kinds.checker (String.make 64 'a')) then
        failf "the claim kept the sha256: prefix or lost the digest");
  expect_refused "a checker without the prefix"
    "Bad_checker"
    (Verdict_kinds.make ~kind:Verdict_kinds.Well_formed
       ~checker:(String.make 64 'a') ~cited:[ "x" ]);
  expect_refused "a 63-character checker digest" "Bad_checker"
    (Verdict_kinds.make ~kind:Verdict_kinds.Well_formed
       ~checker:("sha256:" ^ String.make 63 'a') ~cited:[ "x" ]);
  expect_refused "an uppercase checker digest" "Bad_checker"
    (Verdict_kinds.make ~kind:Verdict_kinds.Well_formed
       ~checker:("sha256:" ^ String.make 64 'A') ~cited:[ "x" ]);
  (* LENS-TOTAL cites three inputs: S1, S2 and the from steps. *)
  expect_refused "a LENS-TOTAL claim citing two inputs" "Cited_inputs"
    (Verdict_kinds.make ~kind:Verdict_kinds.Lens_total ~checker
       ~cited:[ "s1"; "s2" ]);
  (match
     Verdict_kinds.make ~kind:Verdict_kinds.Projection ~checker
       ~cited:[ "program"; "chain" ]
   with
  | Ok _ -> ()
  | Error error ->
      failf "a PROJECTION claim was refused with %s" (error_tag error))

(* R1: WELL-FORMED is required before any other schema claim; PROJECTION is
   not a schema claim and is exempt. *)
let check_prerequisite () =
  (match Verdict_kinds.check_prerequisite [ Verdict_kinds.Well_formed ] with
  | Ok () -> ()
  | Error error ->
      failf "WELL-FORMED alone was refused with %s" (error_tag error));
  (match
     Verdict_kinds.check_prerequisite
       [ Verdict_kinds.Well_formed; Verdict_kinds.Lens_total ]
   with
  | Ok () -> ()
  | Error error ->
      failf "WELL-FORMED with LENS-TOTAL was refused with %s" (error_tag error));
  (match Verdict_kinds.check_prerequisite [ Verdict_kinds.Lens_sampled ] with
  | Error Verdict_kinds.Missing_well_formed -> ()
  | Error error ->
      failf "LENS-SAMPLED alone was refused with %s, expected Missing_well_formed"
        (error_tag error)
  | Ok () -> failf "LENS-SAMPLED was accepted without WELL-FORMED");
  (match Verdict_kinds.check_prerequisite [ Verdict_kinds.Projection ] with
  | Ok () -> ()
  | Error error ->
      failf "PROJECTION alone was refused with %s" (error_tag error));
  match Verdict_kinds.check_prerequisite [] with
  | Ok () -> ()
  | Error error -> failf "an empty claim list was refused with %s" (error_tag error)

let () =
  check_vocabulary ();
  check_inputs ();
  check_coverage_and_cadence ();
  check_lens_evidence ();
  check_make ();
  check_prerequisite ();
  if !failures > 0 then begin
    Printf.printf "verdict-kinds-conformance: %d failure(s)\n" !failures;
    exit 1
  end;
  Printf.printf "verdict-kinds-conformance: ok\n"
