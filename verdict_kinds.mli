(* Public interface for Midden.Verdict_kinds
   (spec.midden.borg.claims#claims/verdict-kinds). *)

type kind =
  | Well_formed
  | Lens_total
  | Lens_sampled
  | Conforms
  | Projection

val all : kind list

val spelling : kind -> string

val of_string : string -> kind option

type input =
  | Schema_value
  | From_steps
  | Program_lens
  | Corpus
  | Document
  | Projection_program
  | Log_prefix

val inputs : kind -> input list

val covers_all_documents : kind -> bool

val sampled : kind -> bool

type cadence = At_registration | On_demand

val cadence : kind -> cadence

type lens_evidence = Builtin_steps | Program

val earned_lens_kind : lens_evidence -> kind

type error =
  | Bad_checker of string
  | Cited_inputs of { kind : kind; expected : int; got : int }
  | Program_lens_total
  | Not_a_lens_claim of kind
  | Missing_well_formed

val string_of_error : error -> string

val checker_hash : string -> (string, error) result

type claim = { kind : kind; checker : string; cited : string list }

val make :
  kind:kind -> checker:string -> cited:string list -> (claim, error) result

val check_lens_kind : lens_evidence -> kind -> (unit, error) result

val check_prerequisite : kind list -> (unit, error) result
