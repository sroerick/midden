(* Midden.Claim_levels (spec.midden.borg.claims#claims/three-levels): the
   same split tuna's gate receipts use (observation / verdict /
   reproduction), applied to data shapes.

   1. IDENTITY. A schema value's hash. Free, automatic, and NOT a claim: two
      parties with the same hash are talking about the same shape, and the
      hash says nothing about whether the shape is sensible, adopted, or
      compatible with anything.
   2. ATTESTATION. "Identity X registered this schema as card v2, for this
      reason." The registration commit itself -- author, actor, reason, tx,
      at -- attested, not proven. Its strength is the identity that made it,
      so the interface says which it is.
   3. VERDICT. A statement a prim-free tuna program decides from hashed
      inputs, citing the checker's hash, its inputs, its result hash and its
      step count. Anyone can re-execute it and compare without access to the
      store or the claimant. The only level that is checked rather than
      trusted.

   The rule the levels exist to state: never present a level-2 fact as a
   level-3 one. There is no conversion from [attestation] to [verdict], the
   two are distinct types with disjoint fields, and [as_verdict] refuses
   every attestation it is shown. *)

(* Identities and checker/input/result hashes share one spelling: the
   "sha256:" prefix and 64 lowercase hex digits, stored bare. *)
let hash_prefix = "sha256:"
let is_lower_hex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

let bare_hash atom =
  let plen = String.length hash_prefix in
  let len = String.length atom in
  if len <> plen + 64 || not (String.equal (String.sub atom 0 plen) hash_prefix)
  then None
  else
    let rec all_hex i = i >= len || (is_lower_hex atom.[i] && all_hex (i + 1)) in
    if all_hex plen then Some (String.sub atom plen 64) else None

type level = Level_identity | Level_attestation | Level_verdict

let spelling = function
  | Level_identity -> "identity"
  | Level_attestation -> "attestation"
  | Level_verdict -> "verdict"

(* Level 1. An identity is a hash and nothing else; the type has no field in
   which a statement about the shape could be carried. *)
type identity = { hash : string }

(* Level 2. The registration commit: who registered, under which actor and
   reason, in which tx, at which time, and how strong that signer is. *)
type signer_kind = Human | Review | Agent

(* Explicit strength ordering, strongest first: Human > Review > Agent. An
   agent's registration is weaker evidence than one a human or a separate
   review identity confirmed. *)
let strength = function Human -> 3 | Review -> 2 | Agent -> 1

let compare_strength a b = compare (strength a) (strength b)
let outranks a b = strength a > strength b

type attestation = {
  identity : identity;
  author : string;
  actor : string;
  reason : string;
  tx : string;
  at : string;
  signer_kind : signer_kind;
}

(* Level 3. A verifiable result: the checker that decided it (by hash), the
   inputs it was handed (by hash), the hash of its result and how many steps
   it took. Re-execution needs nothing but these. *)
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

let string_of_error = function
  | Bad_identity atom ->
      Printf.sprintf
        "bad identity hash %S: expected \"sha256:\" and 64 lowercase hex characters"
        atom
  | Bad_checker atom ->
      Printf.sprintf
        "bad checker hash %S: expected \"sha256:\" and 64 lowercase hex characters"
        atom
  | Bad_result atom ->
      Printf.sprintf
        "bad result hash %S: expected \"sha256:\" and 64 lowercase hex characters"
        atom
  | Bad_input atom ->
      Printf.sprintf
        "bad input hash %S: expected \"sha256:\" and 64 lowercase hex characters"
        atom
  | Negative_step_count count ->
      Printf.sprintf "a verdict cannot cite %d step(s)" count
  | Empty_field name -> Printf.sprintf "attestation field %S is empty" name
  | Attested_not_verified ->
      "an attestation is attested, not verified; only a checker result is a verdict"
  | Not_a_claim level ->
      Printf.sprintf "a %s is not a claim at all" (spelling level)

let identity atom =
  match bare_hash atom with
  | Some hash -> Ok { hash }
  | None -> Error (Bad_identity atom)

let attest ~identity ~author ~actor ~reason ~tx ~at ~signer_kind =
  let empties =
    List.filter_map
      (fun (name, value) -> if String.equal value "" then Some name else None)
      [ ("author", author); ("actor", actor); ("reason", reason); ("tx", tx); ("at", at) ]
  in
  match empties with
  | name :: _ -> Error (Empty_field name)
  | [] -> Ok { identity; author; actor; reason; tx; at; signer_kind }

let verdict ~checker ~inputs ~result ~step_count =
  if step_count < 0 then Error (Negative_step_count step_count)
  else
    match bare_hash checker with
    | None -> Error (Bad_checker checker)
    | Some checker_hash -> (
        match bare_hash result with
        | None -> Error (Bad_result result)
        | Some result_hash -> (
            let rec normalize_inputs acc = function
              | [] -> Ok (List.rev acc)
              | atom :: rest -> (
                  match bare_hash atom with
                  | Some h -> normalize_inputs (h :: acc) rest
                  | None -> Error atom)
            in
            match normalize_inputs [] inputs with
            | Error atom -> Error (Bad_input atom)
            | Ok inputs -> Ok { checker_hash; inputs; result_hash; step_count }))

(* One presented fact, tagged by the level it actually is. *)
type t = Identity of identity | Attestation of attestation | Verdict of verdict

let level = function
  | Identity _ -> Level_identity
  | Attestation _ -> Level_attestation
  | Verdict _ -> Level_verdict

(* The refusal that makes level 2 unpromotable. [as_verdict] is the only way
   to reach a [verdict] from a [t], and it accepts a verdict and nothing
   else: an attestation stays attested however strong its signer. *)
let as_verdict = function
  | Verdict verdict -> Ok verdict
  | Attestation _ -> Error Attested_not_verified
  | Identity _ -> Error (Not_a_claim Level_identity)

(* The same refusal spelled for the common shape: a caller holding a bare
   attestation (a registration commit) may not present it as checked. *)
let attestation_as_verdict (_ : attestation) : (verdict, error) result =
  Error Attested_not_verified
