(* Midden.Evaluators
   (spec.midden.borg.projections#projections/evaluators): the
   evaluator-neutral core.

   The core knows an evaluator as an interface: given a program hash and
   an input value it produces an output value or a refusal. It does not
   know tree calculus, and it does not depend on tuna or tree-calculus;
   the tuna adapter lives in tuna and depends on this public package.

   Two tiers are named. [Native] is an OCaml function registered under the
   hash of its source, including every compiled declarative form: fast and
   trusted. [Tuna] is a tuna program run fuel-bounded and size-capped
   through tuna's interpreter: pure by construction, so an agent-written
   lens or projection cannot hang the store or reach the network. Only the
   native registry lives here, because running a tuna program is tuna's
   adapter's job.

   The tier policy is explicit, and it is a policy of this interface
   rather than a property of the core: an agent-authored PROGRAM runs on
   the tuna tier only, and is refused on native, because a program the
   system did not write must not be able to loop or reach the network. An
   agent-authored DECLARATIVE FORM compiles to native, because the form
   language cannot do either. System-authored work may use either tier.

   The module does not run a tuna program, compile a form, hash a source,
   read the log, or apply a projection step: it resolves a program hash to
   a native function and states which tier may serve which artifact. *)

module Table = Map.Make (String)

type tier = Native | Tuna

type author = System | Agent

type form = Program | Declarative

type error =
  | Unknown_program of string
  | Duplicate_program of string
  | Invalid_hash of string
  | Tier_refused of { author : author; form : form; tier : tier }
  | Evaluator_error of string

type evaluator = program_hash:string -> Csexp.t -> (Csexp.t, error) result

type t = evaluator Table.t

let string_of_tier = function Native -> "native" | Tuna -> "tuna"

let string_of_author = function System -> "system" | Agent -> "agent"

let string_of_form = function Program -> "program" | Declarative -> "declarative form"

let string_of_error = function
  | Unknown_program program_hash ->
      Printf.sprintf "no native program is registered under %S" program_hash
  | Duplicate_program program_hash ->
      Printf.sprintf "a native program is already registered under %S"
        program_hash
  | Invalid_hash program_hash ->
      Printf.sprintf "program hash %S is empty" program_hash
  | Tier_refused { author; form; tier } ->
      Printf.sprintf "%s-authored %s is refused on the %s tier"
        (string_of_author author) (string_of_form form) (string_of_tier tier)
  | Evaluator_error detail -> Printf.sprintf "the evaluator refused: %s" detail

let empty = Table.empty

let mem t program_hash = Table.mem program_hash t

let find t program_hash = Table.find_opt program_hash t

(* [register t hash evaluator] keys one native evaluator by the hash of its
   source. An empty hash names nothing, and one hash maps to one function:
   two identical declarations must already share a hash, so a second
   registration under one hash is a mistake rather than a replacement. *)
let register t program_hash evaluator =
  if String.equal program_hash "" then Error (Invalid_hash program_hash)
  else if Table.mem program_hash t then Error (Duplicate_program program_hash)
  else Ok (Table.add program_hash evaluator t)

(* [evaluate t hash input] is the native tier's whole job: resolve the hash
   and hand the input over. A hash the registry does not hold is
   [Unknown_program], because only native programs are registered here. *)
let evaluate t program_hash input =
  match find t program_hash with
  | None -> Error (Unknown_program program_hash)
  | Some evaluator -> evaluator ~program_hash input

(* The tier policy: an agent-authored program needs the tuna tier, an
   agent-authored declarative form may compile to native, and the system's
   own work may run on either. *)
let permitted ~author ~form tier =
  match author, form, tier with
  | Agent, Program, Native -> Error (Tier_refused { author; form; tier })
  | System, _, _ | Agent, Declarative, _ | Agent, Program, Tuna -> Ok ()
