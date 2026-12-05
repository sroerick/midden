(* Public interface for Midden.Claim_levels
   (spec.midden.borg.claims#claims/three-levels). Three distinct trust
   levels, kept distinct by the type checker: an identity is not a claim,
   an attestation is attested and not proven, and only a verdict is
   checked. There is no conversion from [attestation] to [verdict]. *)

type level = Level_identity | Level_attestation | Level_verdict

val spelling : level -> string

(* 1. IDENTITY: a content hash, explicitly not a claim. *)
type identity = { hash : string }

(* 2. ATTESTATION: author, actor, reason, tx, at, and the signer's kind with
   an explicit strength ordering Human > Review > Agent. *)
type signer_kind = Human | Review | Agent

val strength : signer_kind -> int

val compare_strength : signer_kind -> signer_kind -> int

val outranks : signer_kind -> signer_kind -> bool

type attestation = {
  identity : identity;
  author : string;
  actor : string;
  reason : string;
  tx : string;
  at : string;
  signer_kind : signer_kind;
}

(* 3. VERDICT: a prim-free checker's result, citing the checker, the inputs
   and the result by hash, plus the step count that reproduces it. *)
type verdict = {
  checker_hash : string;
  inputs : string list;
  result_hash : string;
  step_count : int;
}

type error =
  | Bad_identity of string
  | Bad_checker of string
  | Bad_result of string
  | Bad_input of string
  | Negative_step_count of int
  | Empty_field of string
  | Attested_not_verified
  | Not_a_claim of level

val string_of_error : error -> string

val identity : string -> (identity, error) result

val attest :
  identity:identity ->
  author:string ->
  actor:string ->
  reason:string ->
  tx:string ->
  at:string ->
  signer_kind:signer_kind ->
  (attestation, error) result

val verdict :
  checker:string ->
  inputs:string list ->
  result:string ->
  step_count:int ->
  (verdict, error) result

type t = Identity of identity | Attestation of attestation | Verdict of verdict

val level : t -> level

(* The only path from a presented fact to a verdict, and it refuses
   attestations: never present a level-2 fact as a level-3 one. *)
val as_verdict : t -> (verdict, error) result

val attestation_as_verdict : attestation -> (verdict, error) result
