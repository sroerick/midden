(* Independent conformance suite for Midden.Agent_surface
   (spec.midden.borg.interface#interface/agent-surface). Black-box: it
   consumes Midden.Agent_surface (and the public Schema/Evaluators
   surfaces it builds on) through public operations only and asserts the
   structured refusal constructors. *)

open Midden

let failures = ref 0

let failf fmt =
  Printf.ksprintf
    (fun message ->
      incr failures;
      Printf.printf "agent-surface-conformance: FAIL %s\n" message)
    fmt

let card_schema =
  {
    Schema.name = "card";
    version = 2;
    fields =
      [
        { Schema.name = "lane"; typ = Schema.Ref "lane"; modifiers = [] };
        { Schema.name = "title"; typ = Schema.Atom Schema.String; modifiers = [] };
        {
          Schema.name = "notes";
          typ = Schema.Atom Schema.String;
          modifiers = [ Schema.Optional ];
        };
      ];
    lens = Some (1, [ Schema.Add ("notes", Schema.String, "") ]);
  }

let rich_schema =
  {
    Schema.name = "artifact";
    version = 1;
    fields =
      [
        { Schema.name = "tags"; typ = Schema.List Schema.Int; modifiers = [] };
        { Schema.name = "created_at"; typ = Schema.Atom Schema.Time; modifiers = [] };
        { Schema.name = "digest"; typ = Schema.Atom Schema.Bytes; modifiers = [] };
        { Schema.name = "size"; typ = Schema.Atom Schema.Int; modifiers = [] };
        { Schema.name = "pinned"; typ = Schema.Atom Schema.Bool; modifiers = [] };
        { Schema.name = "meta"; typ = Schema.Atom Schema.Any; modifiers = [] };
        { Schema.name = "labels"; typ = Schema.List Schema.String; modifiers = [] };
      ];
    lens = None;
  }

let describe_test () =
  let described = Agent_surface.describe_schema card_schema in
  if described.Agent_surface.name <> "card" then
    failf "describe lost the schema name";
  if described.Agent_surface.version <> 2 then
    failf "describe lost the version";
  let field_names =
    List.map (fun (f : Schema.field) -> f.name) described.Agent_surface.fields
  in
  if field_names <> [ "lane"; "notes"; "title" ] then
    failf "describe_schema did not normalize fields in byte order: [%s]"
      (String.concat "; " field_names);
  if described.Agent_surface.lens <> Some (1, [ Schema.Add ("notes", Schema.String, "") ]) then
    failf "describe lost the lens chain";
  (* Samples for every field type are deterministic and validate under their schema *)
  List.iter
    (fun s ->
      let d = Agent_surface.describe_schema s in
      (match Schema.validate_document s d.Agent_surface.sample with
      | Ok _ -> ()
      | Error error ->
          failf "sample for %s does not validate: %s" s.Schema.name
            (Schema.string_of_error error));
      if Agent_surface.describe_schema s <> d then
        failf "describe_schema is not deterministic for %s" s.Schema.name)
    [ card_schema; rich_schema ];
  (* Empty registry renders cleanly *)
  let empty = Agent_surface.describe ~schemas:[] ~projections:[] in
  if
    Agent_surface.to_csexp empty
    <> Csexp.List
         [ Csexp.Atom "describe";
           Csexp.List [ Csexp.Atom "schemas" ];
           Csexp.List [ Csexp.Atom "projections" ] ]
  then failf "empty describe rendering is non-canonical";
  (* Canonical ordering: different input orderings yield identical Csexp *)
  let p_cards =
    { Agent_surface.name = "cards-by-lane"; columns = [ "lane"; "count" ]; lag = 3 }
  in
  let p_artifacts =
    { Agent_surface.name = "artifacts-by-tag"; columns = [ "tag"; "id" ]; lag = 0 }
  in
  let s_a =
    Agent_surface.describe ~schemas:[ card_schema; rich_schema ]
      ~projections:[ p_cards; p_artifacts ]
  in
  let s_b =
    Agent_surface.describe ~schemas:[ rich_schema; card_schema ]
      ~projections:[ p_artifacts; p_cards ]
  in
  let rendered_a = Agent_surface.to_csexp s_a in
  let rendered_b = Agent_surface.to_csexp s_b in
  if rendered_a <> rendered_b then
    failf "describe to_csexp depends on caller input ordering";
  let encoded = Csexp.encode rendered_a in
  (match Csexp.decode encoded with
  | Ok decoded -> if decoded <> rendered_a then failf "the rendering does not round-trip"
  | Error error -> failf "the rendering does not decode: %s" (Csexp.string_of_error error));
  match rendered_a with
  | Csexp.List
      [ Csexp.Atom "describe";
        Csexp.List
          [ Csexp.Atom "schemas";
            Csexp.List [ Csexp.Atom "schema"; _; Csexp.List [ Csexp.Atom "sample"; _ ] ];
            Csexp.List
              [ Csexp.Atom "schema"; _;
                Csexp.List [ Csexp.Atom "lens"; Csexp.Atom "1"; Csexp.Atom "1" ];
                Csexp.List [ Csexp.Atom "sample"; _ ] ] ];
        Csexp.List
          [ Csexp.Atom "projections";
            Csexp.List
              [ Csexp.Atom "projection"; Csexp.Atom "artifacts-by-tag";
                Csexp.List [ Csexp.Atom "columns"; Csexp.Atom "tag"; Csexp.Atom "id" ];
                Csexp.List [ Csexp.Atom "lag"; Csexp.Atom "0" ] ];
            Csexp.List
              [ Csexp.Atom "projection"; Csexp.Atom "cards-by-lane";
                Csexp.List [ Csexp.Atom "columns"; Csexp.Atom "lane"; Csexp.Atom "count" ];
                Csexp.List [ Csexp.Atom "lag"; Csexp.Atom "3" ] ] ] ] -> ()
  | _ -> failf "describe to_csexp shape or canonical ordering mismatch"

let why_test () =
  let commit =
    {
      Log_commits.seq = 7;
      entity = "card-1";
      prev = None;
      head = Some "sha256:head";
      schema = Some "card";
      author = "agent:ada";
      actor = Some "worker-3";
      reason = Some "lane move";
      tx = "tx-9";
      at = "2026-12-02T00:00:00Z";
      chain = "sha256:chain";
    }
  in
  let tombstone =
    {
      Log_commits.seq = 8;
      entity = "card-1";
      prev = Some "sha256:head";
      head = None;
      schema = None;
      author = "system";
      actor = None;
      reason = None;
      tx = "tx-10";
      at = "2026-12-02T00:05:00Z";
      chain = "sha256:chain2";
    }
  in
  let entry = Agent_surface.why_of_commit commit in
  if entry.Agent_surface.seq <> 7 then failf "why lost the seq";
  if entry.Agent_surface.author <> "agent:ada" then failf "why lost the author";
  if entry.Agent_surface.actor <> Some "worker-3" then failf "why lost the actor";
  if entry.Agent_surface.reason <> Some "lane move" then failf "why lost the reason";
  if entry.Agent_surface.tx <> "tx-9" then failf "why lost the tx";
  if entry.Agent_surface.head <> Some "sha256:head" then failf "why lost the head";
  if Agent_surface.why_to_csexp [] <> Csexp.List [ Csexp.Atom "history" ] then
    failf "empty why_to_csexp mismatch";
  let history = Agent_surface.why [ tombstone; commit ] in
  if List.length history <> 2 then failf "why dropped a commit";
  match Agent_surface.why_to_csexp history with
  | Csexp.List
      [ Csexp.Atom "history";
        Csexp.List
          [ Csexp.Atom "commit";
            Csexp.List [ Csexp.Atom "seq"; Csexp.Atom "8" ];
            Csexp.List [ Csexp.Atom "author"; Csexp.Atom "system" ];
            Csexp.List [ Csexp.Atom "tx"; Csexp.Atom "tx-10" ] ];
        Csexp.List
          [ Csexp.Atom "commit";
            Csexp.List [ Csexp.Atom "seq"; Csexp.Atom "7" ];
            Csexp.List [ Csexp.Atom "author"; Csexp.Atom "agent:ada" ];
            Csexp.List [ Csexp.Atom "actor"; Csexp.Atom "worker-3" ];
            Csexp.List [ Csexp.Atom "reason"; Csexp.Atom "lane move" ];
            Csexp.List [ Csexp.Atom "tx"; Csexp.Atom "tx-9" ];
            Csexp.List [ Csexp.Atom "head"; Csexp.Atom "sha256:head" ] ] ] -> ()
  | _ -> failf "the history rendering order or optional fields mismatch"

let conflict_test () =
  let c = Agent_surface.conflict ~entity:"card-1" ~current_head:"sha256:head" in
  (match c with
  | Agent_surface.Conflict { entity; current_head } ->
      if entity <> "card-1" then failf "conflict lost the entity";
      if current_head <> "sha256:head" then
        failf "conflict lost the current head"
  | _ -> failf "conflict built the wrong constructor");
  (match Agent_surface.refusal_to_csexp c with
  | Csexp.List
      [ Csexp.Atom "conflict";
        Csexp.List [ Csexp.Atom "entity"; Csexp.Atom "card-1" ];
        Csexp.List [ Csexp.Atom "current-head"; Csexp.Atom "sha256:head" ] ] -> ()
  | _ -> failf "the conflict rendering omits entity or current-head");
  if
    Agent_surface.string_of_refusal c
    <> "conflict on \"card-1\": current head is \"sha256:head\""
  then failf "conflict string_of_refusal mismatch: %s" (Agent_surface.string_of_refusal c)

let validation_test () =
  (* a bad field value names the field, the cited schema and the type *)
  let wrong_title =
    Csexp.List
      [ Csexp.List [ Csexp.Atom "lane"; Csexp.Atom "lane-1" ];
        Csexp.List [ Csexp.Atom "title"; Csexp.List [ Csexp.Atom "nested" ] ] ]
  in
  let happy =
    Csexp.List
      [ Csexp.List [ Csexp.Atom "lane"; Csexp.Atom "lane-1" ];
        Csexp.List [ Csexp.Atom "title"; Csexp.Atom "hi" ] ]
  in
  let unordered_doc =
    Csexp.List
      [ Csexp.List [ Csexp.Atom "title"; Csexp.Atom "hi" ];
        Csexp.List [ Csexp.Atom "lane"; Csexp.Atom "lane-1" ] ]
  in
  (match Agent_surface.check_document card_schema wrong_title with
  | Error (Agent_surface.Validation { schema; field; expected }) ->
      if schema <> "card" then failf "a validation refusal cited the wrong schema";
      if field <> "title" then
        failf "a validation refusal named the wrong field: %s" field;
      if expected <> Schema.Atom Schema.String then
        failf "a validation refusal named the wrong expected type"
  | Error refusal ->
      failf "a bad field produced the wrong refusal: %s"
        (Agent_surface.string_of_refusal refusal)
  | Ok _ -> failf "a bad field value was accepted");
  (* a missing required field names that field *)
  let missing_title =
    Csexp.List [ Csexp.List [ Csexp.Atom "lane"; Csexp.Atom "lane-1" ] ]
  in
  (match Agent_surface.check_document card_schema missing_title with
  | Error (Agent_surface.Validation { field = "title"; _ }) -> ()
  | Error refusal ->
      failf "a missing field produced the wrong refusal: %s"
        (Agent_surface.string_of_refusal refusal)
  | Ok _ -> failf "a document missing a required field was accepted");
  (* undeclared field produces a plain Refused citing schema and key *)
  let undeclared =
    Csexp.List
      [ Csexp.List [ Csexp.Atom "extra"; Csexp.Atom "x" ];
        Csexp.List [ Csexp.Atom "lane"; Csexp.Atom "lane-1" ];
        Csexp.List [ Csexp.Atom "title"; Csexp.Atom "hi" ] ]
  in
  (match Agent_surface.check_document card_schema undeclared with
  | Error (Agent_surface.Refused msg)
    when msg = "schema \"card\" has no field \"extra\"" -> ()
  | Error refusal ->
      failf "undeclared key produced wrong refusal: %s"
        (Agent_surface.string_of_refusal refusal)
  | Ok _ -> failf "undeclared key was accepted");
  (* malformed 3-element pair is NOT misclassified as undeclared key *)
  let malformed_pair =
    Csexp.List [ Csexp.List [ Csexp.Atom "bogus"; Csexp.Atom "a"; Csexp.Atom "b" ] ]
  in
  (match Agent_surface.check_document card_schema malformed_pair with
  | Error (Agent_surface.Refused msg)
    when msg = "bad document: a record is a list of (key value) pairs" -> ()
  | Error refusal ->
      failf "malformed pair misclassified: %s"
        (Agent_surface.string_of_refusal refusal)
  | Ok _ -> failf "malformed pair was accepted");
  (* duplicate keys with an extra key is NOT misclassified as undeclared key *)
  let duplicate_keys =
    Csexp.List
      [ Csexp.List [ Csexp.Atom "lane"; Csexp.Atom "l1" ];
        Csexp.List [ Csexp.Atom "lane"; Csexp.Atom "l2" ];
        Csexp.List [ Csexp.Atom "bogus"; Csexp.Atom "x" ] ]
  in
  (match Agent_surface.check_document card_schema duplicate_keys with
  | Error (Agent_surface.Refused msg)
    when msg = "bad document: document contains duplicate keys" -> ()
  | Error refusal ->
      failf "duplicate keys misclassified: %s"
        (Agent_surface.string_of_refusal refusal)
  | Ok _ -> failf "duplicate keys were accepted");
  (* non-canonical key order is refused clearly *)
  (match Agent_surface.check_document card_schema unordered_doc with
  | Error (Agent_surface.Refused msg)
    when msg = "bad document: document keys are not in canonical byte order" -> ()
  | Error refusal ->
      failf "non-canonical key order produced wrong refusal: %s"
        (Agent_surface.string_of_refusal refusal)
  | Ok _ -> failf "non-canonical key order was accepted");
  (* happy path returns canonical record *)
  (match Agent_surface.check_document card_schema happy with
  | Ok canonical ->
      if canonical <> happy then
        failf "a valid document was not returned canonical"
  | Error refusal ->
      failf "a valid document was refused: %s" (Agent_surface.string_of_refusal refusal));
  (* Every field_type renders accurately in refusal_to_csexp and string_of_refusal *)
  let type_cases =
    [
      (Schema.Atom Schema.String, ":string");
      (Schema.Atom Schema.Int, ":int");
      (Schema.Atom Schema.Bool, ":bool");
      (Schema.Atom Schema.Time, ":time");
      (Schema.Atom Schema.Bytes, ":bytes");
      (Schema.Atom Schema.Any, ":any");
      (Schema.Ref "lane", ":ref lane");
      (Schema.List Schema.Int, ":list :int");
      (Schema.List Schema.String, ":list :string");
    ]
  in
  List.iter
    (fun (typ, expected_spelling) ->
      let r = Agent_surface.validation rich_schema ~field:"f" ~expected:typ in
      (match Agent_surface.refusal_to_csexp r with
      | Csexp.List
          [ Csexp.Atom "refusal"; Csexp.Atom "validation";
            Csexp.List [ Csexp.Atom "schema"; Csexp.Atom "artifact" ];
            Csexp.List [ Csexp.Atom "field"; Csexp.Atom "f" ];
            Csexp.List [ Csexp.Atom "expected"; Csexp.Atom got ] ]
        when got = expected_spelling -> ()
      | _ ->
          failf "validation csexp expected %s for type" expected_spelling);
      let s = Agent_surface.string_of_refusal r in
      let want =
        Printf.sprintf "refused by schema \"artifact\": field \"f\" expects %s"
          expected_spelling
      in
      if s <> want then failf "validation string_of_refusal got %S want %S" s want)
    type_cases

let tier_test () =
  (match
     Agent_surface.permitted ~author:Evaluators.Agent ~form:Evaluators.Program
       Evaluators.Native
   with
  | Error
      (Agent_surface.Tier
        {
          author = Evaluators.Agent;
          form = Evaluators.Program;
          tier = Evaluators.Native;
        }) -> ()
  | Error refusal ->
      failf "an agent program on native produced the wrong refusal: %s"
        (Agent_surface.string_of_refusal refusal)
  | Ok () -> failf "an agent-authored program was allowed on the native tier");
  let allowed_cases =
    [
      (Evaluators.Agent, Evaluators.Program, Evaluators.Tuna);
      (Evaluators.Agent, Evaluators.Declarative, Evaluators.Native);
      (Evaluators.Agent, Evaluators.Declarative, Evaluators.Tuna);
      (Evaluators.System, Evaluators.Program, Evaluators.Native);
      (Evaluators.System, Evaluators.Program, Evaluators.Tuna);
      (Evaluators.System, Evaluators.Declarative, Evaluators.Native);
      (Evaluators.System, Evaluators.Declarative, Evaluators.Tuna);
    ]
  in
  List.iter
    (fun (author, form, tier) ->
      match Agent_surface.permitted ~author ~form tier with
      | Ok () -> ()
      | Error refusal ->
          failf "permitted refused allowed case: %s"
            (Agent_surface.string_of_refusal refusal))
    allowed_cases;
  let refused =
    Agent_surface.Tier
      {
        author = Evaluators.Agent;
        form = Evaluators.Program;
        tier = Evaluators.Native;
      }
  in
  (match Agent_surface.refusal_to_csexp refused with
  | Csexp.List
      [ Csexp.Atom "refusal"; Csexp.Atom "tier";
        Csexp.List [ Csexp.Atom "author"; Csexp.Atom "agent" ];
        Csexp.List [ Csexp.Atom "form"; Csexp.Atom "program" ];
        Csexp.List [ Csexp.Atom "tier"; Csexp.Atom "native" ] ] -> ()
  | _ -> failf "the tier rendering omits author, form or tier");
  if
    Agent_surface.string_of_refusal refused
    <> "agent-authored program is not permitted on the native tier"
  then failf "tier string_of_refusal mismatch: %s" (Agent_surface.string_of_refusal refused)

let () =
  describe_test ();
  why_test ();
  conflict_test ();
  validation_test ();
  tier_test ();
  if !failures > 0 then begin
    Printf.printf "agent-surface-conformance: %d failure(s)\n" !failures;
    exit 1
  end;
  Printf.printf "agent-surface-conformance: ok\n"
