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

let describe_test () =
  let described = Agent_surface.describe_schema card_schema in
  if described.Agent_surface.name <> "card" then
    failf "describe lost the schema name";
  if described.Agent_surface.version <> 2 then
    failf "describe lost the version";
  if List.length described.Agent_surface.fields <> 3 then
    failf "describe lost a field";
  if described.Agent_surface.lens <> Some (1, [ Schema.Add ("notes", Schema.String, "") ]) then
    failf "describe lost the lens chain";
  (* the sample is deterministic and validates under its own schema *)
  (match Schema.validate_document card_schema described.Agent_surface.sample with
  | Ok _ -> ()
  | Error error ->
      failf "the sample does not validate: %s" (Schema.string_of_error error));
  if Agent_surface.describe_schema card_schema <> described then
    failf "describe is not deterministic";
  let surface =
    Agent_surface.describe ~schemas:[ card_schema ]
      ~projections:
        [ { Agent_surface.name = "cards-by-lane"; columns = [ "lane"; "count" ]; lag = 3 } ]
  in
  let rendered = Agent_surface.to_csexp surface in
  let encoded = Csexp.encode rendered in
  (match Csexp.decode encoded with
  | Ok decoded -> if decoded <> rendered then failf "the rendering does not round-trip"
  | Error error -> failf "the rendering does not decode: %s" (Csexp.string_of_error error));
  match rendered with
  | Csexp.List (Csexp.Atom "describe" :: _) -> ()
  | _ -> failf "the rendering is not a describe form"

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
  let entry = Agent_surface.why_of_commit commit in
  if entry.Agent_surface.seq <> 7 then failf "why lost the seq";
  if entry.Agent_surface.author <> "agent:ada" then failf "why lost the author";
  if entry.Agent_surface.actor <> Some "worker-3" then failf "why lost the actor";
  if entry.Agent_surface.reason <> Some "lane move" then failf "why lost the reason";
  if entry.Agent_surface.tx <> "tx-9" then failf "why lost the tx";
  if entry.Agent_surface.head <> Some "sha256:head" then failf "why lost the head";
  let history = Agent_surface.why [ commit ] in
  if List.length history <> 1 then failf "why dropped a commit";
  match Agent_surface.why_to_csexp history with
  | Csexp.List (Csexp.Atom "history" :: Csexp.List (Csexp.Atom "commit" :: _) :: _) -> ()
  | _ -> failf "the history rendering is not a history form"

let conflict_test () =
  match Agent_surface.conflict ~entity:"card-1" ~current_head:"sha256:head" with
  | Agent_surface.Conflict { entity; current_head } ->
      if entity <> "card-1" then failf "conflict lost the entity";
      if current_head <> "sha256:head" then
        failf "conflict lost the current head"
  | _ -> failf "conflict built the wrong constructor";
  match
    Agent_surface.refusal_to_csexp
      (Agent_surface.conflict ~entity:"card-1" ~current_head:"sha256:head")
  with
  | Csexp.List
      [ Csexp.Atom "conflict"; _;
        Csexp.List [ Csexp.Atom "current-head"; Csexp.Atom "sha256:head" ] ] -> ()
  | _ -> failf "the conflict rendering does not carry the current head"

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
  (* the happy path returns the canonical record, keys in byte order *)
  (match Agent_surface.check_document card_schema happy with
  | Ok canonical ->
      if
        canonical
        <> Csexp.List
             [ Csexp.List [ Csexp.Atom "lane"; Csexp.Atom "lane-1" ];
               Csexp.List [ Csexp.Atom "title"; Csexp.Atom "hi" ] ]
      then failf "a valid document was not returned canonical"
  | Error refusal ->
      failf "a valid document was refused: %s" (Agent_surface.string_of_refusal refusal));
  match
    Agent_surface.refusal_to_csexp
      (Agent_surface.validation card_schema ~field:"title"
         ~expected:(Schema.Atom Schema.String))
  with
  | Csexp.List
      [ Csexp.Atom "refusal"; Csexp.Atom "validation";
        Csexp.List [ Csexp.Atom "schema"; Csexp.Atom "card" ];
        Csexp.List [ Csexp.Atom "field"; Csexp.Atom "title" ];
        Csexp.List [ Csexp.Atom "expected"; Csexp.Atom ":string" ] ] -> ()
  | _ -> failf "the validation rendering omits field, schema or type"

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
  (match
     Agent_surface.permitted ~author:Evaluators.Agent ~form:Evaluators.Program
       Evaluators.Tuna
   with
  | Ok () -> ()
  | Error refusal ->
      failf "an agent program was refused on tuna: %s"
        (Agent_surface.string_of_refusal refusal));
  (match
     Agent_surface.permitted ~author:Evaluators.Agent
       ~form:Evaluators.Declarative Evaluators.Native
   with
  | Ok () -> ()
  | Error refusal ->
      failf "an agent declarative form was refused on native: %s"
        (Agent_surface.string_of_refusal refusal));
  (* the refusal rendering names the tier that was refused *)
  match
    Agent_surface.refusal_to_csexp
      (Agent_surface.Tier
         {
           author = Evaluators.Agent;
           form = Evaluators.Program;
           tier = Evaluators.Native;
         })
  with
  | Csexp.List
      [ Csexp.Atom "refusal"; Csexp.Atom "tier"; _;
        Csexp.List [ Csexp.Atom "form"; Csexp.Atom "program" ];
        Csexp.List [ Csexp.Atom "tier"; Csexp.Atom "native" ] ] -> ()
  | _ -> failf "the tier rendering omits author, form or tier"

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
