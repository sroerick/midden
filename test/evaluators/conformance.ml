(* Independent conformance suite for Midden.Evaluators
   (spec.midden.borg.projections#projections/evaluators). Black-box: it
   consumes Midden.Evaluators through its public operations only and
   asserts error constructors. *)

open Midden

let failures = ref 0

let failf fmt =
  Printf.ksprintf
    (fun message ->
      incr failures;
      Printf.printf "evaluators-conformance: FAIL %s\n" message)
    fmt

(* A native projection program: input value in, output value out. *)
let identity ~program_hash:_ input = Ok input

let constant output ~program_hash:_ _input = Ok output

let refusing ~program_hash:_ _input = Error (Evaluators.Evaluator_error "refused")

let registration () =
  let registry = Evaluators.empty in
  if Evaluators.mem registry "sha256:aa" then
    failf "the empty registry holds a program";
  (match Evaluators.register registry "" identity with
  | Error (Evaluators.Invalid_hash hash) ->
      if hash <> "" then failf "Invalid_hash carried the wrong hash"
  | Error _ -> failf "an empty hash produced the wrong error"
  | Ok _ -> failf "an empty hash was registered");
  match Evaluators.register registry "sha256:aa" identity with
  | Error _ -> failf "a fresh registration was refused"
  | Ok registry ->
      if not (Evaluators.mem registry "sha256:aa") then
        failf "a registered program is not in the registry";
      if Evaluators.mem registry "sha256:bb" then
        failf "an unregistered program is in the registry";
      (match Evaluators.find registry "sha256:aa" with
      | None -> failf "find lost a registered program"
      | Some _ -> ());
      if Evaluators.find registry "sha256:bb" <> None then
        failf "find invented a program";
      (match Evaluators.register registry "sha256:aa" identity with
      | Error (Evaluators.Duplicate_program hash) ->
          if hash <> "sha256:aa" then
            failf "Duplicate_program carried the wrong hash"
      | Error _ -> failf "a duplicate registration produced the wrong error"
      | Ok _ -> failf "one hash was registered twice")

let evaluation () =
  let register t hash evaluator =
    match Evaluators.register t hash evaluator with
    | Ok t -> t
    | Error error ->
        failf "setup failed: %s" (Evaluators.string_of_error error);
        t
  in
  let registry = Evaluators.empty in
  let registry = register registry "sha256:id" identity in
  let registry =
    register registry "sha256:const" (constant (Csexp.Atom "out"))
  in
  let registry = register registry "sha256:no" refusing in
  let input = Csexp.List [ Csexp.Atom "card"; Csexp.Atom "1" ] in
  (match Evaluators.evaluate registry "sha256:id" input with
  | Ok output ->
      if output <> input then failf "identity changed its input"
  | Error error ->
      failf "identity failed: %s" (Evaluators.string_of_error error));
  (match Evaluators.evaluate registry "sha256:const" input with
  | Ok output ->
      if output <> Csexp.Atom "out" then failf "a constant returned something else"
  | Error error ->
      failf "a constant failed: %s" (Evaluators.string_of_error error));
  (match Evaluators.evaluate registry "sha256:no" input with
  | Error (Evaluators.Evaluator_error "refused") -> ()
  | Error _ -> failf "a refusal produced the wrong error"
  | Ok _ -> failf "a refusing program returned a value");
  match Evaluators.evaluate registry "sha256:missing" input with
  | Error (Evaluators.Unknown_program hash) ->
      if hash <> "sha256:missing" then
        failf "Unknown_program carried the wrong hash"
  | Error _ -> failf "an unknown program produced the wrong error"
  | Ok _ -> failf "an unknown program produced a value"

let policy () =
  let permitted author form tier =
    Evaluators.permitted ~author ~form tier
  in
  (match permitted Evaluators.Agent Evaluators.Program Evaluators.Native with
  | Error
      (Evaluators.Tier_refused
        { author = Evaluators.Agent; form = Evaluators.Program; tier = Evaluators.Native })
    -> ()
  | Error _ -> failf "an agent program on native produced the wrong error"
  | Ok () -> failf "an agent-authored program was allowed on native");
  (match permitted Evaluators.Agent Evaluators.Program Evaluators.Tuna with
  | Ok () -> ()
  | Error error ->
      failf "an agent program was refused on tuna: %s"
        (Evaluators.string_of_error error));
  (match permitted Evaluators.Agent Evaluators.Declarative Evaluators.Native with
  | Ok () -> ()
  | Error error ->
      failf "an agent declarative form was refused on native: %s"
        (Evaluators.string_of_error error));
  (match permitted Evaluators.Agent Evaluators.Declarative Evaluators.Tuna with
  | Ok () -> ()
  | Error error ->
      failf "an agent declarative form was refused on tuna: %s"
        (Evaluators.string_of_error error));
  (match permitted Evaluators.System Evaluators.Program Evaluators.Native with
  | Ok () -> ()
  | Error error ->
      failf "a system program was refused on native: %s"
        (Evaluators.string_of_error error));
  match permitted Evaluators.System Evaluators.Program Evaluators.Tuna with
  | Ok () -> ()
  | Error error ->
      failf "a system program was refused on tuna: %s"
        (Evaluators.string_of_error error)

let diagnostics () =
  if Evaluators.string_of_tier Evaluators.Native <> "native" then
    failf "the native tier rendered unexpectedly";
  if Evaluators.string_of_tier Evaluators.Tuna <> "tuna" then
    failf "the tuna tier rendered unexpectedly";
  if Evaluators.string_of_author Evaluators.System <> "system" then
    failf "the system author rendered unexpectedly";
  if Evaluators.string_of_author Evaluators.Agent <> "agent" then
    failf "the agent author rendered unexpectedly";
  if Evaluators.string_of_form Evaluators.Program <> "program" then
    failf "the program form rendered unexpectedly";
  if Evaluators.string_of_form Evaluators.Declarative <> "declarative form" then
    failf "the declarative form rendered unexpectedly";
  let rendered =
    Evaluators.string_of_error (Evaluators.Unknown_program "sha256:zz")
  in
  if rendered <> "no native program is registered under \"sha256:zz\"" then
    failf "an unknown program rendered unexpectedly: %s" rendered

let () =
  registration ();
  evaluation ();
  policy ();
  diagnostics ();
  if !failures > 0 then begin
    Printf.printf "evaluators-conformance: %d failure(s)\n" !failures;
    exit 1
  end;
  Printf.printf "evaluators-conformance: ok\n"
