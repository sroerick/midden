(* Independent conformance suite for Midden.Claim_practice
   (spec.midden.borg.claims#claims/practice).

   Black-box: every case goes through the public interface of
   Midden.Claim_practice (and Midden.Borge_binding / Midden.Verdict_kinds
   where they meet). It asserts error constructors, never message text. *)

open Midden

let failures = ref 0

let failf fmt =
  Printf.ksprintf
    (fun message ->
      incr failures;
      Printf.printf "claim-practice-conformance: FAIL %s\n" message)
    fmt

let error_tag = function
  | Claim_practice.Malformed_path _ -> "Malformed_path"
  | Claim_practice.Bad_date _ -> "Bad_date"
  | Claim_practice.Bad_schema_version _ -> "Bad_schema_version"
  | Claim_practice.Bad_lens_range _ -> "Bad_lens_range"
  | Claim_practice.Bad_seq _ -> "Bad_seq"
  | Claim_practice.Bad_registration_version _ -> "Bad_registration_version"
  | Claim_practice.Missing_well_formed _ -> "Missing_well_formed"
  | Claim_practice.Missing_lens_claim _ -> "Missing_lens_claim"
  | Claim_practice.Bad_lens_kind -> "Bad_lens_kind"
  | Claim_practice.Program_lens_total -> "Program_lens_total"
  | Claim_practice.Agent_built_in_lens_not_total ->
      "Agent_built_in_lens_not_total"
  | Claim_practice.Pending_review -> "Pending_review"
  | Claim_practice.Corpus_not_accepted -> "Corpus_not_accepted"
  | Claim_practice.Bad_citation _ -> "Bad_citation"
  | Claim_practice.Unknown_claim _ -> "Unknown_claim"
  | Claim_practice.Duplicate_claim _ -> "Duplicate_claim"
  | Claim_practice.Unknown_checker _ -> "Unknown_checker"
  | Claim_practice.Same_checker _ -> "Same_checker"
  | Claim_practice.Bad_checker _ -> "Bad_checker"

let expect_ok label = function
  | Ok v -> Some v
  | Error err ->
      failf "%s was refused with %s" label (error_tag err);
      None

let expect_refused label expected_tag = function
  | Ok _ -> failf "%s was accepted" label
  | Error err ->
      if String.equal (Claim_practice.string_of_error err) "" then
        failf "%s produced empty string_of_error" label;
      let actual = error_tag err in
      if actual <> expected_tag then
        failf "%s was refused with %s, expected %s" label actual expected_tag

let checker_a = String.make 64 'a'
let checker_b = String.make 64 'b'
let checker_c = String.make 64 'c'

let schema_path_v1 = "u.roerick.claim.2026-12-04.schema.demo.card.1"
let schema_path_v2 = "u.roerick.claim.2026-12-04.schema.demo.card.2"
let lens_path_1_2 = "u.roerick.claim.2026-12-04.lens.demo.card.1-2"
let proj_path_42 = "u.roerick.claim.2026-12-04.projection.demo.board.42"

(* Claim path grammar: parse, validate, format round-trip, and refusals. *)
let check_path_grammar () =
  let check_valid label raw expected_kind expected_tail =
    match expect_ok (label ^ " parse") (Claim_practice.parse raw) with
    | None -> ()
    | Some parsed ->
        if not (String.equal parsed.Claim_practice.identity "roerick") then
          failf "%s parsed wrong identity %S" label parsed.identity;
        if not (String.equal parsed.date "2026-12-04") then
          failf "%s parsed wrong date %S" label parsed.date;
        if parsed.kind <> expected_kind then
          failf "%s parsed wrong kind" label;
        if not (String.equal parsed.app "demo") then
          failf "%s parsed wrong app %S" label parsed.app;
        if not (String.equal parsed.tail expected_tail) then
          failf "%s parsed wrong tail %S" label parsed.tail;
        let formatted = Claim_practice.format parsed in
        if not (String.equal formatted raw) then
          failf "%s format round-trip produced %S, expected %S" label formatted
            raw;
        ignore (expect_ok (label ^ " validate") (Claim_practice.validate raw))
  in
  check_valid "schema path" schema_path_v1 Claim_practice.Schema "1";
  check_valid "lens path" lens_path_1_2 Claim_practice.Lens "1-2";
  check_valid "projection path" proj_path_42 Claim_practice.Projection "42";
  (* Leap-year calendar dates. *)
  ignore
    (expect_ok "2024 leap day"
       (Claim_practice.validate
          "u.alice.claim.2024-02-29.schema.demo.card.1"));
  ignore
    (expect_ok "2000 century leap day"
       (Claim_practice.validate
          "u.alice.claim.2000-02-29.schema.demo.card.1"));
  (* Malformed paths. *)
  expect_refused "empty path" "Malformed_path" (Claim_practice.parse "");
  expect_refused "too few segments" "Malformed_path"
    (Claim_practice.parse "u.alice.claim.2026-12-04.schema.demo.card");
  expect_refused "too many segments" "Malformed_path"
    (Claim_practice.parse "u.alice.claim.2026-12-04.schema.demo.card.1.extra");
  expect_refused "wrong prefix" "Malformed_path"
    (Claim_practice.parse "x.alice.claim.2026-12-04.schema.demo.card.1");
  expect_refused "wrong claim literal" "Malformed_path"
    (Claim_practice.parse "u.alice.verdict.2026-12-04.schema.demo.card.1");
  expect_refused "empty identity" "Malformed_path"
    (Claim_practice.parse "u..claim.2026-12-04.schema.demo.card.1");
  expect_refused "empty app" "Malformed_path"
    (Claim_practice.parse "u.alice.claim.2026-12-04.schema..card.1");
  expect_refused "empty name" "Malformed_path"
    (Claim_practice.parse "u.alice.claim.2026-12-04.schema.demo..1");
  expect_refused "unknown kind" "Malformed_path"
    (Claim_practice.parse "u.alice.claim.2026-12-04.conforms.demo.card.1");
  expect_refused "space in path" "Malformed_path"
    (Claim_practice.parse "u.alice.claim.2026-12-04.schema.demo.my card.1");
  expect_refused "tab in path" "Malformed_path"
    (Claim_practice.parse "u.alice.claim.2026-12-04.schema.demo.card\t.1");
  expect_refused "newline in path" "Malformed_path"
    (Claim_practice.parse "u.alice.claim.2026-12-04.schema.demo.card.1\n");
  (* Bad dates. *)
  expect_refused "non-leap Feb 29" "Bad_date"
    (Claim_practice.parse "u.alice.claim.2026-02-29.schema.demo.card.1");
  expect_refused "2100 non-leap Feb 29" "Bad_date"
    (Claim_practice.parse "u.alice.claim.2100-02-29.schema.demo.card.1");
  expect_refused "April 31" "Bad_date"
    (Claim_practice.parse "u.alice.claim.2026-04-31.schema.demo.card.1");
  expect_refused "month 13" "Bad_date"
    (Claim_practice.parse "u.alice.claim.2026-13-01.schema.demo.card.1");
  expect_refused "month 00" "Bad_date"
    (Claim_practice.parse "u.alice.claim.2026-00-10.schema.demo.card.1");
  expect_refused "day 00" "Bad_date"
    (Claim_practice.parse "u.alice.claim.2026-01-00.schema.demo.card.1");
  expect_refused "year before 1970" "Bad_date"
    (Claim_practice.parse "u.alice.claim.1969-12-31.schema.demo.card.1");
  expect_refused "wrong date separator" "Bad_date"
    (Claim_practice.parse "u.alice.claim.2026/12/04.schema.demo.card.1");
  expect_refused "short month" "Bad_date"
    (Claim_practice.parse "u.alice.claim.2026-1-04.schema.demo.card.1");
  expect_refused "non-digit date" "Bad_date"
    (Claim_practice.parse "u.alice.claim.abcd-12-04.schema.demo.card.1");
  (* Bad schema versions. *)
  expect_refused "schema version 0" "Bad_schema_version"
    (Claim_practice.parse "u.alice.claim.2026-12-04.schema.demo.card.0");
  expect_refused "schema version leading zero" "Bad_schema_version"
    (Claim_practice.parse "u.alice.claim.2026-12-04.schema.demo.card.01");
  expect_refused "schema version non-digit" "Bad_schema_version"
    (Claim_practice.parse "u.alice.claim.2026-12-04.schema.demo.card.v2");
  expect_refused "schema version overflow" "Bad_schema_version"
    (Claim_practice.parse
       "u.alice.claim.2026-12-04.schema.demo.card.99999999999999999999999999");
  (* Bad lens ranges. *)
  expect_refused "lens missing dash" "Bad_lens_range"
    (Claim_practice.parse "u.alice.claim.2026-12-04.lens.demo.card.2");
  expect_refused "lens equal versions" "Bad_lens_range"
    (Claim_practice.parse "u.alice.claim.2026-12-04.lens.demo.card.2-2");
  expect_refused "lens reversed versions" "Bad_lens_range"
    (Claim_practice.parse "u.alice.claim.2026-12-04.lens.demo.card.3-2");
  expect_refused "lens zero from" "Bad_lens_range"
    (Claim_practice.parse "u.alice.claim.2026-12-04.lens.demo.card.0-1");
  expect_refused "lens leading zero" "Bad_lens_range"
    (Claim_practice.parse "u.alice.claim.2026-12-04.lens.demo.card.01-2");
  expect_refused "lens extra dash" "Bad_lens_range"
    (Claim_practice.parse "u.alice.claim.2026-12-04.lens.demo.card.1-2-3");
  expect_refused "lens overflow" "Bad_lens_range"
    (Claim_practice.parse
       "u.alice.claim.2026-12-04.lens.demo.card.1-99999999999999999999999999");
  (* Bad projection seq. *)
  expect_refused "projection seq 0" "Bad_seq"
    (Claim_practice.parse "u.alice.claim.2026-12-04.projection.demo.board.0");
  expect_refused "projection seq leading zero" "Bad_seq"
    (Claim_practice.parse "u.alice.claim.2026-12-04.projection.demo.board.07");
  expect_refused "projection seq non-digit" "Bad_seq"
    (Claim_practice.parse "u.alice.claim.2026-12-04.projection.demo.board.seq1");
  expect_refused "projection seq overflow" "Bad_seq"
    (Claim_practice.parse
       "u.alice.claim.2026-12-04.projection.demo.board.99999999999999999999999999")

(* R1: every schema version ships with WELL-FORMED; v2+ also requires
   LENS-TOTAL or LENS-SAMPLED. *)
let check_r1_registration () =
  expect_refused "v0 registration" "Bad_registration_version"
    (Claim_practice.check_registration ~version:0
       ~claims:[ Verdict_kinds.Well_formed ]);
  expect_refused "negative version registration" "Bad_registration_version"
    (Claim_practice.check_registration ~version:(-1)
       ~claims:[ Verdict_kinds.Well_formed ]);
  expect_refused "v1 without claims" "Missing_well_formed"
    (Claim_practice.check_registration ~version:1 ~claims:[]);
  expect_refused "v1 with only lens" "Missing_well_formed"
    (Claim_practice.check_registration ~version:1
       ~claims:[ Verdict_kinds.Lens_total ]);
  ignore
    (expect_ok "v1 with WELL-FORMED"
       (Claim_practice.check_registration ~version:1
          ~claims:[ Verdict_kinds.Well_formed ]));
  expect_refused "v2 without WELL-FORMED" "Missing_well_formed"
    (Claim_practice.check_registration ~version:2
       ~claims:[ Verdict_kinds.Lens_total ]);
  expect_refused "v2 without lens claim" "Missing_lens_claim"
    (Claim_practice.check_registration ~version:2
       ~claims:[ Verdict_kinds.Well_formed ]);
  expect_refused "v2 with non-lens extra claim" "Missing_lens_claim"
    (Claim_practice.check_registration ~version:2
       ~claims:[ Verdict_kinds.Well_formed; Verdict_kinds.Conforms ]);
  ignore
    (expect_ok "v2 with WELL-FORMED + LENS-TOTAL"
       (Claim_practice.check_registration ~version:2
          ~claims:[ Verdict_kinds.Well_formed; Verdict_kinds.Lens_total ]));
  ignore
    (expect_ok "v2 with WELL-FORMED + LENS-SAMPLED"
       (Claim_practice.check_registration ~version:2
          ~claims:[ Verdict_kinds.Lens_sampled; Verdict_kinds.Well_formed ]));
  expect_refused "v3 without lens claim" "Missing_lens_claim"
    (Claim_practice.check_registration ~version:3
       ~claims:[ Verdict_kinds.Well_formed; Verdict_kinds.Projection ])

(* R2: agent-registered versions require LENS-TOTAL; program lenses from an
   agent stay pending until a human or review identity accepts both the
   LENS-SAMPLED claim and its corpus. *)
let check_r2_agent_lens () =
  ignore
    (expect_ok "agent built-in LENS-TOTAL"
       (Claim_practice.check_agent_lens ~registrant:Claim_practice.Agent
          ~evidence:Verdict_kinds.Builtin_steps
          ~claimed:Verdict_kinds.Lens_total ~reviewer:None
          ~corpus_accepted:false));
  expect_refused "agent built-in LENS-SAMPLED" "Agent_built_in_lens_not_total"
    (Claim_practice.check_agent_lens ~registrant:Claim_practice.Agent
       ~evidence:Verdict_kinds.Builtin_steps
       ~claimed:Verdict_kinds.Lens_sampled ~reviewer:(Some "roerick")
       ~corpus_accepted:true);
  expect_refused "agent built-in non-lens kind" "Bad_lens_kind"
    (Claim_practice.check_agent_lens ~registrant:Claim_practice.Agent
       ~evidence:Verdict_kinds.Builtin_steps
       ~claimed:Verdict_kinds.Well_formed ~reviewer:None
       ~corpus_accepted:false);
  expect_refused "agent program LENS-TOTAL" "Program_lens_total"
    (Claim_practice.check_agent_lens ~registrant:Claim_practice.Agent
       ~evidence:Verdict_kinds.Program ~claimed:Verdict_kinds.Lens_total
       ~reviewer:(Some "roerick") ~corpus_accepted:true);
  expect_refused "agent program non-lens kind" "Bad_lens_kind"
    (Claim_practice.check_agent_lens ~registrant:Claim_practice.Agent
       ~evidence:Verdict_kinds.Program ~claimed:Verdict_kinds.Conforms
       ~reviewer:(Some "roerick") ~corpus_accepted:true);
  expect_refused "agent program without reviewer" "Pending_review"
    (Claim_practice.check_agent_lens ~registrant:Claim_practice.Agent
       ~evidence:Verdict_kinds.Program ~claimed:Verdict_kinds.Lens_sampled
       ~reviewer:None ~corpus_accepted:true);
  expect_refused "agent program blank reviewer" "Pending_review"
    (Claim_practice.check_agent_lens ~registrant:Claim_practice.Agent
       ~evidence:Verdict_kinds.Program ~claimed:Verdict_kinds.Lens_sampled
       ~reviewer:(Some "   ") ~corpus_accepted:true);
  expect_refused "agent program without corpus acceptance" "Corpus_not_accepted"
    (Claim_practice.check_agent_lens ~registrant:Claim_practice.Agent
       ~evidence:Verdict_kinds.Program ~claimed:Verdict_kinds.Lens_sampled
       ~reviewer:(Some "roerick") ~corpus_accepted:false);
  ignore
    (expect_ok "agent program reviewed and corpus accepted"
       (Claim_practice.check_agent_lens ~registrant:Claim_practice.Agent
          ~evidence:Verdict_kinds.Program ~claimed:Verdict_kinds.Lens_sampled
          ~reviewer:(Some "roerick") ~corpus_accepted:true));
  (* Human and System registrants still obey Verdict_kinds.check_lens_kind. *)
  ignore
    (expect_ok "human built-in LENS-TOTAL"
       (Claim_practice.check_agent_lens ~registrant:Claim_practice.Human
          ~evidence:Verdict_kinds.Builtin_steps
          ~claimed:Verdict_kinds.Lens_total ~reviewer:None
          ~corpus_accepted:false));
  ignore
    (expect_ok "human program LENS-SAMPLED without separate reviewer"
       (Claim_practice.check_agent_lens ~registrant:Claim_practice.Human
          ~evidence:Verdict_kinds.Program ~claimed:Verdict_kinds.Lens_sampled
          ~reviewer:None ~corpus_accepted:false));
  ignore
    (expect_ok "system program LENS-SAMPLED"
       (Claim_practice.check_agent_lens ~registrant:Claim_practice.System
          ~evidence:Verdict_kinds.Program ~claimed:Verdict_kinds.Lens_sampled
          ~reviewer:None ~corpus_accepted:false));
  expect_refused "human program LENS-TOTAL" "Program_lens_total"
    (Claim_practice.check_agent_lens ~registrant:Claim_practice.Human
       ~evidence:Verdict_kinds.Program ~claimed:Verdict_kinds.Lens_total
       ~reviewer:None ~corpus_accepted:false);
  expect_refused "system non-lens kind" "Bad_lens_kind"
    (Claim_practice.check_agent_lens ~registrant:Claim_practice.System
       ~evidence:Verdict_kinds.Builtin_steps
       ~claimed:Verdict_kinds.Projection ~reviewer:None
       ~corpus_accepted:false)

(* R3: the book pins the hash and cites the claims; a pinned schema with no
   claims is a lint warning, never a pass by silence. *)
let check_r3_book_pins () =
  let hash_pin = "sha256:" ^ checker_a in
  let book =
    Csexp.List
      [
        Csexp.List
          [
            Csexp.Atom "data-model";
            Csexp.Atom "card";
            Csexp.List [ Csexp.Atom "schema"; Csexp.Atom hash_pin ];
            Csexp.List [ Csexp.Atom "well-formed"; Csexp.Atom schema_path_v2 ];
            Csexp.List [ Csexp.Atom "lens-total"; Csexp.Atom lens_path_1_2 ];
          ];
        Csexp.List
          [
            Csexp.Atom "data-model";
            Csexp.Atom "lane";
            Csexp.List [ Csexp.Atom "schema"; Csexp.Atom hash_pin ];
          ];
      ]
  in
  let pins =
    match Borge_binding.of_csexp book with
    | Ok pins -> pins
    | Error err ->
        failf "book fixture failed Borge_binding.of_csexp: %s"
          (Borge_binding.string_of_error err);
        []
  in
  List.iter
    (fun (pin : Borge_binding.pin) ->
      ignore
        (expect_ok ("pin " ^ pin.name ^ " citations")
           (Claim_practice.check_pin_citations pin)))
    pins;
  (match Claim_practice.pins_warnings pins with
  | [ Claim_practice.Missing_claims "lane" ] -> ()
  | _ -> failf "pins_warnings did not warn solely on unclamed pin \"lane\"");
  let bad_wf_wrong_kind : Borge_binding.pin =
    {
      name = "card";
      hash = checker_a;
      well_formed = Some lens_path_1_2;
      lens_total = None;
    }
  in
  expect_refused "well-formed citing lens path" "Bad_citation"
    (Claim_practice.check_pin_citations bad_wf_wrong_kind);
  let bad_wf_malformed : Borge_binding.pin =
    {
      name = "card";
      hash = checker_a;
      well_formed = Some "not-a-claim-path";
      lens_total = None;
    }
  in
  expect_refused "well-formed citing malformed path" "Bad_citation"
    (Claim_practice.check_pin_citations bad_wf_malformed);
  let bad_lens_wrong_kind : Borge_binding.pin =
    {
      name = "card";
      hash = checker_a;
      well_formed = Some schema_path_v2;
      lens_total = Some schema_path_v1;
    }
  in
  expect_refused "lens-total citing schema path" "Bad_citation"
    (Claim_practice.check_pin_citations bad_lens_wrong_kind);
  let bad_lens_proj : Borge_binding.pin =
    {
      name = "card";
      hash = checker_a;
      well_formed = Some schema_path_v2;
      lens_total = Some proj_path_42;
    }
  in
  expect_refused "lens-total citing projection path" "Bad_citation"
    (Claim_practice.check_pin_citations bad_lens_proj)

(* R4: claims are never edited; verdicts (confirmed / stale / refuted) record
   later judgment without touching the claim. *)
let check_r4_immutability_and_verdicts () =
  List.iter
    (fun (v, s) ->
      if not (String.equal (Claim_practice.string_of_verdict v) s) then
        failf "string_of_verdict did not spell %S" s;
      match Claim_practice.verdict_of_string s with
      | Some parsed when parsed = v -> ()
      | _ -> failf "verdict_of_string %S did not round-trip" s)
    [
      (Claim_practice.Confirmed, "confirmed");
      (Claim_practice.Stale, "stale");
      (Claim_practice.Refuted, "refuted");
    ];
  if Claim_practice.verdict_of_string "pending" <> None then
    failf "unknown verdict string parsed";
  (* Invalid add_claim calls. *)
  expect_refused "add_claim malformed path" "Malformed_path"
    (Claim_practice.add_claim Claim_practice.empty ~path:"bad"
       ~checker:checker_a ~version:1);
  expect_refused "add_claim version 0" "Bad_registration_version"
    (Claim_practice.add_claim Claim_practice.empty ~path:schema_path_v1
       ~checker:checker_a ~version:0);
  expect_refused "add_claim prefixed checker" "Bad_checker"
    (Claim_practice.add_claim Claim_practice.empty ~path:schema_path_v1
       ~checker:("sha256:" ^ checker_a) ~version:1);
  expect_refused "add_claim short checker" "Bad_checker"
    (Claim_practice.add_claim Claim_practice.empty ~path:schema_path_v1
       ~checker:(String.make 63 'a') ~version:1);
  expect_refused "add_claim uppercase checker" "Bad_checker"
    (Claim_practice.add_claim Claim_practice.empty ~path:schema_path_v1
       ~checker:(String.make 64 'A') ~version:1);
  (* Valid registration and immutability. *)
  match
    expect_ok "add first claim"
      (Claim_practice.add_claim Claim_practice.empty ~path:schema_path_v1
         ~checker:checker_a ~version:1)
  with
  | None -> ()
  | Some r1 -> (
      expect_refused "re-adding existing claim path (edit attempt)"
        "Duplicate_claim"
        (Claim_practice.add_claim r1 ~path:schema_path_v1 ~checker:checker_b
           ~version:1);
      expect_refused "verdict on unknown claim" "Unknown_claim"
        (Claim_practice.apply_verdict r1 ~path:schema_path_v2
           Claim_practice.Confirmed);
      match
        expect_ok "add second claim"
          (Claim_practice.add_claim r1 ~path:lens_path_1_2 ~checker:checker_a
             ~version:2)
      with
      | None -> ()
      | Some r2 -> (
          let claims_before = r2.Claim_practice.claims in
          match
            expect_ok "apply Confirmed"
              (Claim_practice.apply_verdict r2 ~path:schema_path_v1
                 Claim_practice.Confirmed)
          with
          | None -> ()
          | Some r3 -> (
              match
                expect_ok "apply Refuted"
                  (Claim_practice.apply_verdict r3 ~path:schema_path_v1
                     Claim_practice.Refuted)
              with
              | None -> ()
              | Some r4 ->
                  if r4.Claim_practice.claims <> claims_before then
                    failf "apply_verdict modified registered claims";
                  if
                    Claim_practice.verdicts_of r4 ~path:schema_path_v1
                    <> [ Claim_practice.Confirmed; Claim_practice.Refuted ]
                  then
                    failf "verdicts_of did not preserve chronological order";
                  if Claim_practice.verdicts_of r4 ~path:lens_path_1_2 <> []
                  then failf "verdicts leaked onto another claim path")))

(* R5: checkers are versioned values; retiring a checker marks claims under
   the old checker Stale without deleting them. *)
let check_r5_retire_checker () =
  let r = Claim_practice.empty in
  match
    expect_ok "seed claim 1"
      (Claim_practice.add_claim r ~path:schema_path_v1 ~checker:checker_a
         ~version:1)
  with
  | None -> ()
  | Some r -> (
      match
        expect_ok "seed claim 2"
          (Claim_practice.add_claim r ~path:lens_path_1_2 ~checker:checker_a
             ~version:2)
      with
      | None -> ()
      | Some r -> (
          match
            expect_ok "seed claim 3 under checker_b"
              (Claim_practice.add_claim r ~path:proj_path_42 ~checker:checker_b
                 ~version:1)
          with
          | None -> ()
          | Some r -> (
              match
                expect_ok "confirm claim 1"
                  (Claim_practice.apply_verdict r ~path:schema_path_v1
                     Claim_practice.Confirmed)
              with
              | None -> ()
              | Some r -> (
                  expect_refused "retire bad old_checker" "Bad_checker"
                    (Claim_practice.retire_checker r ~old_checker:"short"
                       ~new_checker:checker_c);
                  expect_refused "retire bad new_checker" "Bad_checker"
                    (Claim_practice.retire_checker r ~old_checker:checker_a
                       ~new_checker:("sha256:" ^ checker_c));
                  expect_refused "retire same checker" "Same_checker"
                    (Claim_practice.retire_checker r ~old_checker:checker_a
                       ~new_checker:checker_a);
                  expect_refused "retire unknown checker" "Unknown_checker"
                    (Claim_practice.retire_checker r ~old_checker:checker_c
                       ~new_checker:checker_b);
                  let claims_before = r.Claim_practice.claims in
                  match
                    expect_ok "retire checker_a -> checker_c"
                      (Claim_practice.retire_checker r ~old_checker:checker_a
                         ~new_checker:checker_c)
                  with
                  | None -> ()
                  | Some retired -> (
                      if retired.Claim_practice.claims <> claims_before then
                        failf "retire_checker deleted or mutated claims";
                      if
                        Claim_practice.verdicts_of retired ~path:schema_path_v1
                        <> [ Claim_practice.Confirmed; Claim_practice.Stale ]
                      then
                        failf
                          "retire_checker did not append Stale after Confirmed";
                      if
                        Claim_practice.verdicts_of retired ~path:lens_path_1_2
                        <> [ Claim_practice.Stale ]
                      then failf "retire_checker did not mark lens claim Stale";
                      if
                        Claim_practice.verdicts_of retired ~path:proj_path_42
                        <> []
                      then
                        failf
                          "retire_checker touched claim under another checker";
                      (* Idempotent when already Stale. *)
                      match
                        expect_ok "retire checker_a again (idempotent)"
                          (Claim_practice.retire_checker retired
                             ~old_checker:checker_a ~new_checker:checker_c)
                      with
                      | None -> ()
                      | Some retired2 -> (
                          if
                            Claim_practice.verdicts_of retired2
                              ~path:lens_path_1_2
                            <> [ Claim_practice.Stale ]
                          then
                            failf
                              "repeated retire_checker duplicated Stale verdict";
                          (* Re-minting at a new path under new_checker keeps old claim. *)
                          let reminted =
                            "u.roerick.claim.2026-12-05.schema.demo.card.1"
                          in
                          match
                            expect_ok "re-mint under new checker"
                              (Claim_practice.add_claim retired2 ~path:reminted
                                 ~checker:checker_c ~version:1)
                          with
                          | None -> ()
                          | Some final ->
                              if List.length final.Claim_practice.claims <> 4
                              then
                                failf
                                  "expected 4 preserved claims after re-minting, got %d"
                                  (List.length final.claims);
                              if
                                Claim_practice.verdicts_of final ~path:reminted
                                <> []
                              then failf "new claim inherited stale verdicts"))))))

let () =
  check_path_grammar ();
  check_r1_registration ();
  check_r2_agent_lens ();
  check_r3_book_pins ();
  check_r4_immutability_and_verdicts ();
  check_r5_retire_checker ();
  if !failures > 0 then begin
    Printf.printf "claim-practice-conformance: %d failure(s)\n" !failures;
    exit 1
  end;
  Printf.printf "claim-practice-conformance: ok\n"
