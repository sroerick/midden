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
    i >= n
    ||
    let c = s.[i] in
    c > ' ' && c <= '~' && c <> '.' && check (i + 1)
  in
  n > 0 && check 0

let has_whitespace s =
  let n = String.length s in
  let rec check i =
    i < n
    &&
    match s.[i] with
    | ' ' | '\t' | '\n' | '\r' -> true
    | _ -> check (i + 1)
  in
  check 0

let is_digits s =
  let n = String.length s in
  let rec check i =
    i >= n || (s.[i] >= '0' && s.[i] <= '9' && check (i + 1))
  in
  n > 0 && check 0

let is_leap_year y =
  (y mod 4 = 0 && y mod 100 <> 0) || y mod 400 = 0

let days_in_month year = function
  | 1 | 3 | 5 | 7 | 8 | 10 | 12 -> 31
  | 4 | 6 | 9 | 11 -> 30
  | 2 -> if is_leap_year year then 29 else 28
  | _ -> 0

let valid_date s =
  if String.length s <> 10 || s.[4] <> '-' || s.[7] <> '-' then false
  else
    let year_s = String.sub s 0 4 in
    let month_s = String.sub s 5 2 in
    let day_s = String.sub s 8 2 in
    if not (is_digits year_s && is_digits month_s && is_digits day_s) then false
    else
      let year = int_of_string year_s in
      let month = int_of_string month_s in
      let day = int_of_string day_s in
      year >= 1970 && year <= 9999 && month >= 1 && month <= 12 && day >= 1
      && day <= days_in_month year month

let parse_positive_int s =
  if not (is_digits s) || s.[0] = '0' then None
  else
    match int_of_string_opt s with
    | Some n when n >= 1 -> Some n
    | _ -> None

let validate_tail kind tail =
  match kind with
  | Schema -> (
      match parse_positive_int tail with
      | Some _ -> Ok ()
      | None -> Error (Bad_schema_version tail))
  | Lens -> (
      match String.index_opt tail '-' with
      | None -> Error (Bad_lens_range tail)
      | Some i -> (
          let from_s = String.sub tail 0 i in
          let to_s = String.sub tail (i + 1) (String.length tail - i - 1) in
          match (parse_positive_int from_s, parse_positive_int to_s) with
          | Some from_, Some to_ when from_ < to_ -> Ok ()
          | _ -> Error (Bad_lens_range tail)))
  | Projection -> (
      match parse_positive_int tail with
      | Some _ -> Ok ()
      | None -> Error (Bad_seq tail))

let parse_segments atom =
  match String.split_on_char '.' atom with
  | [ prefix; identity; claim; date; kind_s; app; name; tail ] ->
      if not (String.equal prefix "u") || not (String.equal claim "claim") then
        Error
          (Malformed_path
             "expected u.<id>.claim.<date>.<kind>.<app>.<name>.<tail>")
      else if not (is_valid_segment identity) then
        Error (Malformed_path "empty or malformed identity")
      else if not (is_valid_segment app) then
        Error (Malformed_path "empty or malformed app")
      else if not (is_valid_segment name) then
        Error (Malformed_path "empty or malformed name")
      else (
        match kind_of_string kind_s with
        | None ->
            Error (Malformed_path (Printf.sprintf "unknown kind %S" kind_s))
        | Some kind -> (
            if not (valid_date date) then Error (Bad_date date)
            else
              match validate_tail kind tail with
              | Error e -> Error e
              | Ok () -> Ok { identity; date; kind; app; name; tail }))
  | _ -> Error (Malformed_path "expected 8 dot-separated segments")

let parse atom =
  if has_whitespace atom then Error (Malformed_path "unexpected whitespace")
  else parse_segments atom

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
  else if
    version >= 2
    && not
         (List.mem Verdict_kinds.Lens_total claims
         || List.mem Verdict_kinds.Lens_sampled claims)
  then Error (Missing_lens_claim version)
  else Ok ()

(* R2 *)

type registrant = Human | Agent | System

let check_agent_lens ~registrant ~evidence ~claimed ~reviewer ~corpus_accepted =
  match Verdict_kinds.check_lens_kind evidence claimed with
  | Error Verdict_kinds.Program_lens_total -> Error Program_lens_total
  | Error
      ( Verdict_kinds.Not_a_lens_claim _
      | Verdict_kinds.Bad_checker _
      | Verdict_kinds.Cited_inputs _
      | Verdict_kinds.Missing_well_formed ) ->
      Error Bad_lens_kind
  | Ok () -> (
      match (registrant, evidence, claimed) with
      | (Human | System), _, _ -> Ok ()
      | Agent, Verdict_kinds.Builtin_steps, Verdict_kinds.Lens_total -> Ok ()
      | Agent, Verdict_kinds.Builtin_steps, Verdict_kinds.Lens_sampled ->
          Error Agent_built_in_lens_not_total
      | Agent, Verdict_kinds.Program, Verdict_kinds.Lens_sampled -> (
          match reviewer with
          | None -> Error Pending_review
          | Some r when String.equal (String.trim r) "" -> Error Pending_review
          | Some _ when not corpus_accepted -> Error Corpus_not_accepted
          | Some _ -> Ok ())
      | Agent, Verdict_kinds.Program, Verdict_kinds.Lens_total ->
          Error Program_lens_total
      | Agent, _, _ -> Error Bad_lens_kind)

(* R3 *)

type warning = Missing_claims of string

let check_pin_citations (pin : Borge_binding.pin) =
  let check_well_formed () =
    match pin.well_formed with
    | None -> Ok ()
    | Some atom -> (
        match parse atom with
        | Ok { kind = Schema; _ } -> Ok ()
        | Ok _ | Error _ -> Error (Bad_citation atom))
  in
  let check_lens_total () =
    match pin.lens_total with
    | None -> Ok ()
    | Some atom -> (
        match parse atom with
        | Ok { kind = Lens; _ } -> Ok ()
        | Ok _ | Error _ -> Error (Bad_citation atom))
  in
  match check_well_formed () with
  | Error _ as e -> e
  | Ok () -> check_lens_total ()

let pins_warnings (pins : Borge_binding.pin list) =
  List.filter_map
    (fun (pin : Borge_binding.pin) ->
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
        | Ok bare ->
            if
              List.exists
                (fun (c : registered_claim) -> String.equal c.path path)
                record.claims
            then Error (Duplicate_claim path)
            else
              Ok
                {
                  claims = { path; checker = bare; version } :: record.claims;
                  verdicts = record.verdicts;
                })

let apply_verdict (record : record) ~path verdict =
  if
    List.exists
      (fun (c : registered_claim) -> String.equal c.path path)
      record.claims
  then
    Ok { claims = record.claims; verdicts = (path, verdict) :: record.verdicts }
  else Error (Unknown_claim path)

let verdicts_of (record : record) ~path =
  record.verdicts
  |> List.filter (fun (p, _) -> String.equal p path)
  |> List.map snd
  |> List.rev

let latest_verdict (record : record) path =
  match List.find_opt (fun (p, _) -> String.equal p path) record.verdicts with
  | None -> None
  | Some (_, v) -> Some v

(* R5 *)

let retire_checker (record : record) ~old_checker ~new_checker =
  match checker_bare old_checker with
  | Error e -> Error e
  | Ok old_bare -> (
      match checker_bare new_checker with
      | Error e -> Error e
      | Ok new_bare ->
          if String.equal old_bare new_bare then Error (Same_checker old_bare)
          else
            let to_retire =
              List.filter
                (fun (c : registered_claim) -> String.equal c.checker old_bare)
                record.claims
            in
            if to_retire = [] then Error (Unknown_checker old_bare)
            else
              let add_stale (record : record) (c : registered_claim) =
                if latest_verdict record c.path = Some Stale then record
                else
                  {
                    claims = record.claims;
                    verdicts = (c.path, Stale) :: record.verdicts;
                  }
              in
              Ok (List.fold_left add_stale record to_retire))
