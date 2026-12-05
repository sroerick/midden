(* Midden.Claim_boundary (spec.midden.borg.claims#claims/boundary): claims
   need tuna; the core does not.

   The core stays evaluator-neutral. It stores claim paths beside a schema
   ref as opaque strings -- it never parses a path, hashes it, or reads the
   claim it names -- and it enforces the deployment POLICY (claims.practice
   R1 and R2) only when that policy is turned on. Minting and verifying a
   claim happen through tuna's existing machinery, outside this package.

   A deployment without tuna runs with the policy off: schemas still have
   identity (the hash) and attestation (the registration), and no verdicts.
   The module says so in its status rather than passing by silence, so an
   interface built on it can present a level-2 fact as a level-2 fact and
   never as a level-3 one.

   R1: every registered version ships with its WELL-FORMED claim, and every
   version after the first ships with a LENS-TOTAL or LENS-SAMPLED claim from
   its predecessor. R2: an agent-registered version requires LENS-TOTAL,
   because an agent may only evolve a shape through built-in steps. *)

module Table = Map.Make (String)

type policy = Off | Enforce_r1_r2

type status = Level_1_2 | Level_1_2_3

type author = Evaluators.author

type cited = { kind : Verdict_kinds.kind; path : string }

type registration = {
  schema : string;
  author : author;
  predecessor : string option;
  cited : cited list;
}

type t = { policy : policy; registrations : registration Table.t }

type error =
  | Empty_schema of string
  | Duplicate_schema of string
  | Empty_claim_path of Verdict_kinds.kind
  | Missing_well_formed of string
  | Missing_lens of string
  | Agent_lens_not_total of string

let string_of_policy = function
  | Off -> "off"
  | Enforce_r1_r2 -> "enforce-r1-r2"

let string_of_status = function
  | Level_1_2 -> "level-1-2"
  | Level_1_2_3 -> "level-1-2-3"

let string_of_error = function
  | Empty_schema schema ->
      Printf.sprintf "schema ref %S is empty: identity starts at a hash" schema
  | Duplicate_schema schema ->
      Printf.sprintf "schema %S is already registered" schema
  | Empty_claim_path kind ->
      Printf.sprintf "a %s claim path is empty"
        (Verdict_kinds.spelling kind)
  | Missing_well_formed schema ->
      Printf.sprintf
        "R1: schema %S ships without its WELL-FORMED claim" schema
  | Missing_lens schema ->
      Printf.sprintf
        "R1: schema %S ships without a LENS-TOTAL or LENS-SAMPLED claim"
        schema
  | Agent_lens_not_total schema ->
      Printf.sprintf
        "R2: agent-registered schema %S requires LENS-TOTAL; a program lens \
         stays pending until a human or review identity accepts it"
        schema

let empty = { policy = Off; registrations = Table.empty }

let policy t = t.policy

let set_policy t policy = { t with policy }

(* Level 3 exists only where a deployment can mint and verify verdicts:
   that is exactly the deployment that turned the policy on. *)
let status t =
  match t.policy with Off -> Level_1_2 | Enforce_r1_r2 -> Level_1_2_3

let accepts_verdicts t = status t = Level_1_2_3

let has_kind kind cited = List.exists (fun c -> c.kind = kind) cited

(* R1 and R2 over one registration, in the order the rules read: identity,
   then the claim that must be there, then the one that must be strong
   enough. *)
let enforce registration =
  if not (has_kind Verdict_kinds.Well_formed registration.cited) then
    Error (Missing_well_formed registration.schema)
  else
    match registration.predecessor with
    | None -> Ok ()
    | Some _ ->
        if
          not
            (has_kind Verdict_kinds.Lens_total registration.cited
            || has_kind Verdict_kinds.Lens_sampled registration.cited)
        then Error (Missing_lens registration.schema)
        else
          match registration.author with
          | Evaluators.Agent
            when not (has_kind Verdict_kinds.Lens_total registration.cited) ->
              Error (Agent_lens_not_total registration.schema)
          | Evaluators.System | Evaluators.Agent -> Ok ()

let empty_path { path; _ } = String.equal path ""

(* Register one schema version and the claim paths that ship with it. With
   the policy off the paths are recorded exactly as given -- the core is
   neutral and mints nothing -- but a path that names nothing is still
   refused, because it would be a claim recorded in silence. With the policy
   on, R1 and R2 are enforced before the version is recorded. *)
let register t registration =
  if String.equal registration.schema "" then
    Error (Empty_schema registration.schema)
  else if Table.mem registration.schema t.registrations then
    Error (Duplicate_schema registration.schema)
  else
    match List.find_opt empty_path registration.cited with
    | Some { kind; _ } -> Error (Empty_claim_path kind)
    | None -> (
        let enforcement =
          match t.policy with
          | Off -> Ok ()
          | Enforce_r1_r2 -> enforce registration
        in
        match enforcement with
        | Error _ as error -> error
        | Ok () ->
            Ok
              {
                t with
                registrations =
                  Table.add registration.schema registration t.registrations;
              })

let find t schema = Table.find_opt schema t.registrations

(* The claims recorded beside a ref, in the order they were registered. *)
let claims t schema =
  match find t schema with None -> [] | Some registration -> registration.cited

(* The same paths as opaque strings, which is all anything outside the
   boundary may see: tuna reads them, the core does not. *)
let claim_paths t schema = List.map (fun c -> c.path) (claims t schema)
