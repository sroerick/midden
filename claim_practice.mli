(* Public interface for Midden.Claim_practice
   (spec.midden.borg.claims#claims/practice). The best-practice rules R1-R5
   over registration, the claim path grammar, and the verdict/checker-versioning
   machinery that claims live under. Minting, verifying and registering stay
   in tuna's machinery; this module decides policy. *)

type error =
  | Malformed_path of string
  | Bad_date of string
  | Bad_schema_version of string
  | Bad_lens_range of string
  | Bad_seq of string
  | Bad_registration_version of int
  | Missing_well_formed of int
  | Missing_lens_claim of int
  | Bad_lens_kind
  | Program_lens_total
  | Agent_built_in_lens_not_total
  | Pending_review
  | Corpus_not_accepted
  | Bad_citation of string
  | Unknown_claim of string
  | Duplicate_claim of string
  | Unknown_checker of string
  | Same_checker of string
  | Bad_checker of string

val string_of_error : error -> string

(* Claim path grammar:
     u.<id>.claim.<date>.schema.<app>.<name>.<version>
     u.<id>.claim.<date>.lens.<app>.<name>.<from>-<to>
     u.<id>.claim.<date>.projection.<app>.<name>.<seq> *)

type kind = Schema | Lens | Projection

type t = {
  identity : string;
  date : string;   (* YYYY-MM-DD *)
  kind : kind;
  app : string;
  name : string;
  tail : string;   (* "2", "1-2" or "42" *)
}

val parse : string -> (t, error) result

val validate : string -> (unit, error) result

val format : t -> string

(* R1: every schema v1 ships with a WELL-FORMED claim; v2+ ships with a
   LENS-TOTAL or LENS-SAMPLED claim from its predecessor. Registration
   stores the claim paths beside the schema ref. *)

val check_registration :
  version:int -> claims:Verdict_kinds.kind list -> (unit, error) result

(* R2: an agent may only evolve a shape through built-in steps, so a
   submission from an agent requires LENS-TOTAL. A program lens from an
   agent stays pending until a human or review identity accepts the
   LENS-SAMPLED claim and its corpus. *)

type registrant = Human | Agent | System

val check_agent_lens :
  registrant:registrant ->
  evidence:Verdict_kinds.lens_evidence ->
  claimed:Verdict_kinds.kind ->
  reviewer:string option ->
  corpus_accepted:bool ->
  (unit, error) result

(* R3: the book pins the hash and cites the claims. A pinned schema with no
   claims is a lint warning, never a silent pass. *)

type warning = Missing_claims of string

val check_pin_citations : Borge_binding.pin -> (unit, error) result

val pins_warnings : Borge_binding.pin list -> warning list

(* R4: claims are never edited; a status transition is a separate verdict
   (Confirmed | Stale | Refuted) that records later judgment without
   touching the claim. *)

type verdict = Confirmed | Stale | Refuted

val verdict_of_string : string -> verdict option

val string_of_verdict : verdict -> string

type registered_claim = {
  path : string;
  checker : string;  (* bare 64-character lowercase hex digest *)
  version : int;
}

type record = {
  claims : registered_claim list;
  verdicts : (string * verdict) list;
}

val empty : record

val add_claim :
  record -> path:string -> checker:string -> version:int -> (record, error) result

val apply_verdict : record -> path:string -> verdict -> (record, error) result

val verdicts_of : record -> path:string -> verdict list

(* R5: checkers are versioned values too. A checker bug is fixed by a new
   checker hash and re-minting; claims under the old checker are marked
   Stale, never deleted. *)

val retire_checker :
  record -> old_checker:string -> new_checker:string -> (record, error) result
