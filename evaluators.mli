(* Public interface for Midden.Evaluators
   (spec.midden.borg.projections#projections/evaluators). The core knows
   an evaluator as an interface, never as tree calculus; the tuna adapter
   lives in tuna and depends on this package, not the other way round. *)

(* The two tiers: [Native] is an OCaml function registered under the hash
   of its source; [Tuna] is a fuel-bounded tuna program, run by tuna's own
   adapter. *)
type tier = Native | Tuna

(* Who authored the artifact the tier must run. *)
type author = System | Agent

(* What the artifact is: a program, or a declarative form. *)
type form = Program | Declarative

type error =
  | Unknown_program of string
  | Duplicate_program of string
  | Invalid_hash of string
  | Tier_refused of { author : author; form : form; tier : tier }
  | Evaluator_error of string

(* One evaluator: given its own program hash and an input value, produce an
   output value or a refusal. *)
type evaluator = program_hash:string -> Csexp.t -> (Csexp.t, error) result

type t

val empty : t

val register : t -> string -> evaluator -> (t, error) result

val mem : t -> string -> bool

val find : t -> string -> evaluator option

val evaluate : t -> string -> Csexp.t -> (Csexp.t, error) result

val permitted : author:author -> form:form -> tier -> (unit, error) result

val string_of_tier : tier -> string

val string_of_author : author -> string

val string_of_form : form -> string

val string_of_error : error -> string
