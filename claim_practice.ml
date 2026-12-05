(* Midden.Claim_practice (spec.midden.borg.claims#claims/practice): the
   best-practice rules R1-R5 over claim registration, plus the claim path
   grammar. Policy only: minting and running checkers are tuna's machinery,
   and the store keeps claim paths beside a schema ref as opaque strings
   (claims.boundary). *)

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

let string_of_error = function
  | Malformed_path detail ->
      Printf.sprintf "malformed claim path: %s" detail
  | Bad_date s -> Printf.sprintf "bad claim date %S: expected YYYY-MM-DD" s
  | Bad_schema_version s -> Printf.sprintf "bad schema version %S" s
  | Bad_lens_range s ->
      Printf.sprintf "bad lens range %S: expected <from>-<to>" s
  | Bad_seq s -> Printf.sprintf "bad projection seq %S" s
  | Bad_registration_version v ->
      Printf.sprintf "schema version %d must be >= 1" v
  | Missing_well_formed v ->
      Printf.sprintf "schema v%d must ship with a WELL-FORMED claim" v
  | Missing_lens_claim v ->
      Printf.sprintf
        "schema v%d (after the first) must ship with a LENS-TOTAL or LENS-SAMPLED claim from its predecessor"
        v
  | Bad_lens_kind -> "the claim is not a lens claim"
  | Program_lens_total -> "a program lens never earns LENS-TOTAL"
  | Agent_built_in_lens_not_total ->
      "an agent-registered version requires LENS-TOTAL"
  | Pending_review ->
      "a program lens from an agent stays pending until a human or review identity accepts the LENS-SAMPLED claim and its corpus"
  | Corpus_not_accepted -> "the review identity has not accepted the corpus"
  | Bad_citation s -> Printf.sprintf "bad claim citation %S" s
  | Unknown_claim s -> Printf.sprintf "unknown claim %S" s
  | Duplicate_claim s -> Printf.sprintf "claim %S is already registered" s
  | Unknown_checker s ->
      Printf.sprintf "no claims are registered under checker %s" s
  | Same_checker s -> Printf.sprintf "the new checker %S is the old checker" s
  | Bad_checker s -> Printf.sprintf "bad checker hash %S" s

(* Claim path grammar:
     u.<id>.claim.<date>.schema.<app>.<name>.<version>
     u.<id>.claim.<date>.lens.<app>.<name>.<from>-<to>
     u.<id>.claim.<date>.projection.<app>.<name>.<seq> *)

type kind = Schema | Lens | Projection

type t = {
  identity : string;
  date : string;
  kind : kind;
  app : string;
  name : string;
  tail : string;
}

let kind_of_string = function
  | "schema" -> Some Schema
  | "lens" -> Some Lens
  | "projection" -> Some Projection
  | _ -> None

let kind_to_string = function
  | Schema -> "schema"
  | Lens -> "lens"
  | Projection -> "projection"

let is_valid_segment s =
  let n = String.length s in
  let rec check i =
    i >= n || (s.[i] <> '.' && check (i + 1))
  in
  n > 0 && check 0

let is_digits s =
  let n = String.length s in
  let rec check i =
    i >= n || (s.[i] >= '0' && s.[i] <= '9' && check (i + 1))
  in
  n > 0 && check 0

let valid_date s =
  let len = String.length s in
  if len <> 10 then false
  else if s.[4] <> '-' || s.[7] <> '-' then false
  else if not (is_digits s) then false
  else
    let year = int_of_string (String.sub s 0 4) in
    let month = int_of_string (String.sub s 5 2) in
    let day = int_of_string (String.sub s 8 2) in
    year >= 1970 && year <= 9999 && month >= 1 && month <= 12 && day >= 1
    && day <= 31

let is_positive_int s = is_digits s && int_of_string s >= 1

let validate_tail kind tail =
  match kind with
  | Schema ->
      if is_positive_int tail then Ok () else Error (Bad_schema_version tail)
  | Lens -> (
      match String.index_opt tail '-' with
      | None -> Error (Bad_lens_range tail)
      | Some i -> (
          let from_s = String.sub tail 0 i in
          let to_s = String.sub tail (i + 1) (String.length tail - i - 1) in
          if is_positive_int from_s && is_positive_int to_s then
            let from_ = int_of_string from_s in
            let to_ = int_of_string to_s in
            if from_ < to_ then Ok () else Error (Bad_lens_range tail)
          else Error (Bad_lens_range tail)))
  | Projection ->
      if is_positive_int tail then Ok () else Error (Bad_seq tail)

let parse_segments atom =
  let segments = String.split_on_char '.' atom in
  if List.length segments <> 8 then
    Error (Malformed_path "expected 8 dot-separated segments")
  else
    let identity = List.nth segments 1 in
    let claim = List.nth segments 2 in
    let date = List.nth segments 3 in
    let kind_s = List.nth segments 4 in
    let app = List.nth segments 5 in
    let name = List.nth segments 6 in
    let tail = List.nth segments 7 in
    if not (is_valid_segment identity) then
      Error (Malformed_path "empty or malformed identity")
    else if not (is_valid_segment app) then
      Error (Malformed_path "empty or malformed app")
    else if not (is_valid_segment name) then
      Error (Malformed_path "empty or malformed name")
    else if not (String.equal List.nth segments 0 "u") || not (String.equal claim "claim")
    then Error (Malformed_path "expected u.<id>.claim.<date>.<kind>.<app>.<name>.<tail>")
    else
      (match kind_of_string kind_s with
       | None -> Error (Malformed_path ("unknown kind %S" ^ kind_s))
       | Some kind ->
           if not (valid_date date) then Error (Bad_date date)
           else
             match validate_tail kind tail with
             | Error e -> Error e
             | Ok () ->
                 Ok { identity; date; kind; app; name; tail })

let parse atom =
  match String.contains atom '\n' || String.contains atom '\t' with
  | true -> Error (Malformed_path "unexpected whitespace")
  | false -> parse_segments atom

let format ({ identity; date; kind; app; name; tail } : t) =
  String.concat "."
    [ "u"; identity; "claim"; date; kind_to_string kind; app; name; tail ]

let validate atom =
  match parse atom with
  | Ok _ -> Ok ()
  | Error e -> Error e

(* R1 *)

let check_registration ~version ~claims =
  if version < 1 then Error (Bad_registration_version version)
  else if not (List.mem Verdict_kinds.Well_formed claims) then
    Error (Missing_well_formed version)
  else if version >= 2 &&
         not (List.mem Verdict_kinds.Lens_total claims ||
              List.mem Verdict_kinds.Lens_sampled claims)
  then Error (Missing_lens_claim version)
  else Ok ()

(* R2 *)

type registrant = Human | Agent | System

let check_agent_lens ~registrant ~evidence ~claimed ~reviewer ~corpus_accepted =
  match registrant with
  | Agent -> (
      match evidence with
      | Verdict_kinds.Builtin_steps ->
          if claimed = Verdict_kinds.Lens_total then Ok ()
          else Error Agent_built_in_lens_not_total
      | Verdict_kinds.Program -> (
          if claimed <> Verdict_kinds.Lens_sampled then Error Program_lens_total
          else match reviewer with
          | None -> Error Pending_review
          | Some _ when not corpus_accepted -> Error Corpus_not_accepted
          | Some _ -> Ok ()))
  | Human | System -> (
      if claimed <> Verdict_kinds.Lens_total && claimed <> Verdict_kinds.Lens_sampled
      then Error Bad_lens_kind
      else
        match Verdict_kinds.check_lens_kind evidence claimed with
        | Ok () -> Ok ()
        | Error (Verdict_kinds.Program_lens_total) -> Error Program_lens_total
        | Error (Verdict_kinds.Not_a_lens_claim _) -> Error Bad_lens_kind
        | Error (Verdict_kinds.Bad_checker _) | Error (Verdict_kinds.Cited_inputs _)
        | Error (Verdict_kinds.Missing_well_formed) -> Error Bad_lens_kind)

(* R3 *)

type warning = Missing_claims of string

let check_pin_citations (pin : Borge_binding.pin) =
  let check_schema_claim atom =
    match parse atom with
    | Ok { kind = Schema } -> Ok ()
    | Ok _ -> Error (Bad_citation atom)
    | Error _ -> Error (Bad_citation atom)
  in
  match pin.well_formed with
  | Some atom ->
      (match check_schema_claim atom with
       | Error e -> return Error e
       | Ok () -> ())
  | None -> ();
  match pin.lens_total with
  | Some atom ->
      (match parse atom with
       | Ok { kind = Lens } -> Ok ()
       | Ok _ -> Error (Bad_citation atom)
       | Error _ -> Error (Bad_citation atom))
  | None -> Ok ()

let pins_warnings (pins : Borge_binding.pin list) =
  List.filter_map
    (fun pin ->
      if pin.well_formed = None && pin.lens_total = None then
        Some (Missing_claims pin.name)
      else None)
    pins

(* R4 *)

type verdict = Confirmed | Stale | Refuted

let verdict_of_string = function
  | "confirmed" -> Some Confirmed
  | "stale" -> Some Stale
  | "refuted" -> Some Refuted
  | _ -> None

let string_of_verdict = function
  | Confirmed -> "confirmed"
  | Stale -> "stale"
  | Refuted -> "refuted"

type registered_claim = {
  path : string;
  checker : string;
  version : int;
}

type record = {
  claims : registered_claim list;
  verdicts : (string * verdict) list;
}

let empty : record = { claims = []; verdicts = [] }

let checker_bare atom =
  match Verdict_kinds.checker_hash ("sha256:" ^ atom) with
  | Ok bare -> Ok bare
  | Error _ -> Error (Bad_checker atom)

let add_claim (record : record) ~path ~checker ~version =
  match parse path with
  | Error e -> Error e
  | Ok _ -> (
      if version < 1 then Error (Bad_registration_version version)
      else
        match checker_bare checker with
        | Error e -> Error e
        | Ok bare -> (
            if List.exists (fun (c : registered_claim) -> String.equal c.path path)
                 record.claims
            then Error (Duplicate_claim path)
            else Ok {
              claims = { path; checker = bare; version } :: record.claims;
              verdicts = record.verdicts;
            }))

let apply_verdict (record : record) ~path ~verdict =
  if List.exists (fun (c : registered_claim) -> String.equal c.path path)
       record.claims
  then Ok { claims = record.claims; verdicts = (path, verdict) :: record.verdicts }
  else Error (Unknown_claim path)

let verdicts_of (record : record) ~path =
  record.verdicts
  |> List.filter (fun (p, _) -> String.equal p path)
  |> List.map snd
  |> List.rev

(* R5 *)

let retire_checker (record : record) ~old_checker ~new_checker =
  (match Verdict_kinds.checker_hash ("sha256:" ^ old_checker) with
   | Error _ -> Error (Bad_checker old_checker)
   | Ok _ -> ())
  |> (function
      | Error e -> Error e
      | Ok () -> (
          match Verdict_kinds.checker_hash ("sha256:" ^ new_checker) with
          | Error _ -> Error (Bad_checker new_checker)
          | Ok _ -> (
              if String.equal old_checker new_checker then
                Error (Same_checker old_checker)
              else
                let to_retire =
                  List.filter
                    (fun (c : registered_claim) -> String.equal c.checker old_checker)
                    record.claims
                in
                if to_retire = [] then Error (Unknown_checker old_checker)
                else
                  let add_stale (record : record) (c : registered_claim) =
                    if List.exists
                         (fun (p, v) -> String.equal p c.path && v = Stale)
                         record.verdicts
                    then record
                    else {
                      claims = record.claims;
                      verdicts = (c.path, Stale) :: record.verdicts;
                    }
                  in
                  Ok (List.fold_left add_stale record to_retire))))
