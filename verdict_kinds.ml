(* Midden.Verdict_kinds (spec.midden.borg.claims#claims/verdict-kinds): the
   claims worth minting, and the structural rules over them.

   Each kind is a pinned, prim-free checker program, and a claim carries the
   checker's bare sha256 digest, so "compatible" always means "compatible
   according to checker H". This module holds the vocabulary: which inputs a
   kind takes, which kinds cover all documents rather than a sample, which
   are minted at registration and which on demand, and the two rules that
   cannot be read off a single claim --
   a program lens never earns LENS-TOTAL, and WELL-FORMED is required before
   any other schema claim (claims.practice R1).

   It decides no verdict. Running a checker is tuna's machinery, and the
   store keeps claim paths beside a schema ref as opaque strings
   (claims.boundary). *)

type kind =
  | Well_formed
  | Lens_total
  | Lens_sampled
  | Conforms
  | Projection

let all = [ Well_formed; Lens_total; Lens_sampled; Conforms; Projection ]

let spelling = function
  | Well_formed -> "well-formed"
  | Lens_total -> "lens-total"
  | Lens_sampled -> "lens-sampled"
  | Conforms -> "conforms"
  | Projection -> "projection"

let of_string spelling_ =
  match spelling_ with
  | "well-formed" -> Some Well_formed
  | "lens-total" -> Some Lens_total
  | "lens-sampled" -> Some Lens_sampled
  | "conforms" -> Some Conforms
  | "projection" -> Some Projection
  | _ -> None

(* The inputs a checker is handed, in the order the kind names them. A lens
   claim cites S1 and S2; LENS-TOTAL cites the (from ...) steps instead of a
   program, LENS-SAMPLED cites both the program and the corpus. *)
type input =
  | Schema_value
  | From_steps
  | Program_lens
  | Corpus
  | Document
  | Projection_program
  | Log_prefix

let inputs = function
  | Well_formed -> [ Schema_value ]
  | Lens_total -> [ Schema_value; Schema_value; From_steps ]
  | Lens_sampled -> [ Schema_value; Schema_value; Program_lens; Corpus ]
  | Conforms -> [ Schema_value; Document ]
  | Projection -> [ Projection_program; Log_prefix ]

(* Only the structural lens is decided over the schemas alone, so only
   LENS-TOTAL covers all documents rather than a sample. *)
let covers_all_documents = function
  | Lens_total -> true
  | Well_formed | Lens_sampled | Conforms | Projection -> false

(* LENS-SAMPLED is weaker by construction: we say so in the claim itself. *)
let sampled = function
  | Lens_sampled -> true
  | Well_formed | Lens_total | Conforms | Projection -> false

(* WELL-FORMED and the lens claims ship with the version they register;
   CONFORMS and PROJECTION are minted for disputes and audits. *)
type cadence = At_registration | On_demand

let cadence = function
  | Well_formed | Lens_total | Lens_sampled -> At_registration
  | Conforms | Projection -> On_demand

(* How a lens was written: the built-in steps are structural, a program lens
   never earns LENS-TOTAL. *)
type lens_evidence = Builtin_steps | Program

let earned_lens_kind = function
  | Builtin_steps -> Lens_total
  | Program -> Lens_sampled

type error =
  | Bad_checker of string
  | Cited_inputs of { kind : kind; expected : int; got : int }
  | Program_lens_total
  | Not_a_lens_claim of kind
  | Missing_well_formed

let string_of_error = function
  | Bad_checker atom ->
      Printf.sprintf
        "bad checker hash %S: expected \"sha256:\" and 64 lowercase hex characters"
        atom
  | Cited_inputs { kind; expected; got } ->
      Printf.sprintf "a %s claim cites %d input hash(es), expected %d"
        (spelling kind) got expected
  | Program_lens_total ->
      "a program lens never earns LENS-TOTAL; mint LENS-SAMPLED and say it covers a corpus"
  | Not_a_lens_claim kind ->
      Printf.sprintf "%s is not a lens claim" (spelling kind)
  | Missing_well_formed ->
      "WELL-FORMED is required before any other schema claim"

let hash_prefix = "sha256:"
let is_lower_hex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

(* A checker is written "sha256:" and exactly 64 lowercase hex digits; the
   returned spelling is the bare digest that identifies the program. *)
let checker_hash atom =
  let plen = String.length hash_prefix in
  let len = String.length atom in
  if len <> plen + 64 || not (String.equal (String.sub atom 0 plen) hash_prefix)
  then Error (Bad_checker atom)
  else
    let rec all_hex i = i >= len || (is_lower_hex atom.[i] && all_hex (i + 1)) in
    if all_hex plen then Ok (String.sub atom plen 64) else Error (Bad_checker atom)

(* A claim is a kind, the checker that decides it, and one hash per input the
   kind declares. *)
type claim = { kind : kind; checker : string; cited : string list }

let make ~kind ~checker ~cited =
  match checker_hash checker with
  | Error _ as error -> error
  | Ok checker ->
      let expected = List.length (inputs kind) in
      if List.length cited <> expected then
        Error (Cited_inputs { kind; expected; got = List.length cited })
      else Ok { kind; checker; cited }

let check_lens_kind evidence claimed =
  match (evidence, claimed) with
  | Program, Lens_total -> Error Program_lens_total
  | (Builtin_steps | Program), (Lens_total | Lens_sampled) -> Ok ()
  | _, other -> Error (Not_a_lens_claim other)

let is_schema_claim = function
  | Well_formed | Lens_total | Lens_sampled | Conforms -> true
  | Projection -> false

(* R1: WELL-FORMED is the cheap claim every schema claim rests on, so a set
   that carries another schema claim without it is refused. PROJECTION is not
   a schema claim and is exempt. *)
let check_prerequisite kinds =
  if List.exists is_schema_claim kinds && not (List.mem Well_formed kinds) then
    Error Missing_well_formed
  else Ok ()
