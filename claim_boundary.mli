(* Public interface for Midden.Claim_boundary
   (spec.midden.borg.claims#claims/boundary). The core never runs a
   checker: it records claim paths beside a schema ref as opaque strings,
   and enforces the deployment policy (claims.practice R1, R2) only when a
   deployment turns it on. Minting and verifying are tuna's machinery, so a
   deployment without tuna runs with the policy off: schemas still have
   identity and attestation, and no verdicts. *)

(* The deployment's choice, not a property of the core. *)
type policy = Off | Enforce_r1_r2

val string_of_policy : policy -> string

(* What the deployment can honestly say. [Level_1_2] is identity and
   attestation only, with no verdicts behind it. *)
type status = Level_1_2 | Level_1_2_3

val string_of_status : status -> string

(* Who registered the version: a human or review identity ([System]), or an
   agent anywhere ([Agent]). *)

type author = Evaluators.author

(* One claim path recorded beside the schema ref. The path is opaque: the
   boundary never parses it, hashes it, or reads what it names. *)
type cited = { kind : Verdict_kinds.kind; path : string }

type registration = {
  schema : string;  (* the schema ref, opaque, as pinned in the book *)
  author : author;
  predecessor : string option;  (* the ref this version evolved from *)
  cited : cited list;
}

type t

val empty : t

val policy : t -> policy

val set_policy : t -> policy -> t

val status : t -> status

val accepts_verdicts : t -> bool

type error =
  | Empty_schema of string
  | Duplicate_schema of string
  | Empty_claim_path of Verdict_kinds.kind
  | Missing_well_formed of string
  | Missing_lens of string
  | Agent_lens_not_total of string

val string_of_error : error -> string

val register : t -> registration -> (t, error) result

val find : t -> string -> registration option

val claims : t -> string -> cited list

val claim_paths : t -> string -> string list
