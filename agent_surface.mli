(* Public interface for Midden.Agent_surface
   (spec.midden.borg.interface#interface/agent-surface). An agent arriving
   cold asks the library three questions: what exists (DESCRIBE), who wrote
   this and why (WHY), and what went wrong (CONFLICT and structured
   refusals). Everything here is pure: no store, no I/O. *)

(* DESCRIBE. One registered schema, flattened so an agent does not have to
   read the schema form itself: its name and version, its fields, its lens
   chain (previous version and steps, when it has one) and a deterministic
   sample document that validates under the schema. *)
type schema = {
  name : string;
  version : int;
  fields : Schema.field list;
  lens : (int * Schema.step list) option;
  sample : Csexp.t;
}

(* One projection as an agent sees it: its name, the columns it publishes,
   and how far it lags the log. *)
type projection = { name : string; columns : string list; lag : int }

type t = { schemas : schema list; projections : projection list }

val describe_schema : Schema.schema -> schema

val describe :
  schemas:Schema.schema list -> projections:projection list -> t

(* Canonical Csexp.t rendering:
     (describe (schemas <schema> ...) (projections <projection> ...))
   with each schema spelling out version, fields, lens chain and sample. *)
val to_csexp : t -> Csexp.t

(* WHY. The commit-provenance summary of one commit: who wrote it, under
   which actor and reason, in which tx, at which seq, and the head it
   produced. [why] keeps the order it is given (newest first). *)
type why = {
  seq : int;
  author : string;
  actor : string option;
  reason : string option;
  tx : string;
  head : string option;
}

val why_of_commit : Log_commits.t -> why

val why : Log_commits.t list -> why list

(* Canonical rendering: (history (commit ...) ...) in the given order. *)
val why_to_csexp : why list -> Csexp.t

(* CONFLICT and REFUSALS. One error shape for the whole surface. A
   conflict always carries the current head, so the retry recipe is
   mechanical; a validation refusal names the field, the schema it cites
   and the expected type; a tier refusal names the author, form and tier
   that Midden.Evaluators.permitted refused. *)
type refusal =
  | Conflict of { entity : string; current_head : string }
  | Validation of { schema : string; field : string; expected : Schema.field_type }
  | Refused of string
  | Tier of {
      author : Evaluators.author;
      form : Evaluators.form;
      tier : Evaluators.tier;
    }

val conflict : entity:string -> current_head:string -> refusal

val validation : Schema.schema -> field:string -> expected:Schema.field_type -> refusal

(* The document check: a valid document is returned canonical, anything
   else is a [Validation] refusal citing the first offending field. *)
val check_document : Schema.schema -> Csexp.t -> (Csexp.t, refusal) result

(* The agent-authored program rule (projections.evaluators): a program is
   tuna-only, a declarative form may run native. Delegates the decision to
   Midden.Evaluators.permitted and re-states a refusal in this shape. *)
val permitted :
  author:Evaluators.author ->
  form:Evaluators.form ->
  Evaluators.tier ->
  (unit, refusal) result

val refusal_to_csexp : refusal -> Csexp.t

val string_of_refusal : refusal -> string
