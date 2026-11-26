(* Midden.Borge_binding (spec.midden.borg.schema#schema/borge-binding): the
   book-side reader for pinned data models.

   A book declares its data model as

     (data-model card
       (schema "sha256:<hash>")
       (well-formed "u.<id>.claim.<date>.schema.<app>.card.2")
       (lens-total  "u.<id>.claim.<date>.lens.<app>.card.1-2"))

   with the name, the schema pin and the optional claim citations in that
   written order, each once. [of_csexp] reads the root form list and returns
   one pin per root-level [data-model] form in document order; the rest of
   the book belongs to Borge and is otherwise ignored. A pin's hash is the
   bare 64-character lowercase hex digest, the same spelling [schema_hash]
   produces, so a book's pin and the store's registration are directly
   comparable. Comparing them is [check]'s job; the lint rule that reports
   the comparison lives with Borge. *)

type pin = {
  name : string;
  hash : string;
  well_formed : string option;
  lens_total : string option;
}

type error =
  | Malformed of string
  | Bad_hash of string
  | Drift of { name : string; pinned : string; registered : string }

let string_of_error = function
  | Malformed detail -> Printf.sprintf "malformed data-model: %s" detail
  | Bad_hash atom ->
      Printf.sprintf
        "bad schema hash %S: expected \"sha256:\" and 64 lowercase hex characters"
        atom
  | Drift { name; pinned; registered } ->
      if String.equal registered "" then
        Printf.sprintf "schema %S is pinned as sha256:%s but nothing is registered under that name"
          name pinned
      else
        Printf.sprintf "schema %S drifts: book pins sha256:%s, store registers sha256:%s"
          name pinned registered

let hash_prefix = "sha256:"

let is_lower_hex c =
  (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

(* A pinned hash is written "sha256:" and exactly 64 lowercase hex digits; the
   returned spelling is the bare digest, so it compares with [schema_hash]. *)
let bare_hash atom =
  let plen = String.length hash_prefix in
  let len = String.length atom in
  if len < plen || not (String.equal (String.sub atom 0 plen) hash_prefix) then
    Error (Bad_hash atom)
  else if len <> plen + 64 then Error (Bad_hash atom)
  else
    let rec all_hex i = i >= len || (is_lower_hex atom.[i] && all_hex (i + 1)) in
    if all_hex plen then Ok (String.sub atom plen 64) else Error (Bad_hash atom)

let schema_hash (schema : Schema.schema) =
  Digestif.SHA256.(
    to_hex (digest_string (Csexp.encode (Schema.to_csexp schema))))

(* Only a root-level [data-model] is the M1 reader's; one found below the root
   is a book-writing mistake, not a pin. *)
let rec nested_data_model = function
  | Csexp.Atom _ -> false
  | Csexp.List (Csexp.Atom "data-model" :: _) -> true
  | Csexp.List children -> List.exists nested_data_model children

let pin_of_form = function
  | Csexp.List (Csexp.Atom "data-model" :: Csexp.Atom name :: rest) ->
      if String.equal name "" then
        Error (Malformed "a data-model names a non-empty schema name")
      else
        let rec go hash well_formed lens_total = function
          | [] -> (
              match hash with
              | None ->
                  Error
                    (Malformed
                       "expected (data-model <name> (schema \"sha256:<hash>\") [(well-formed <claim>)] [(lens-total <claim>)])")
              | Some hash -> Ok { name; hash; well_formed; lens_total })
          | Csexp.List [ Csexp.Atom "schema"; Csexp.Atom spelling ] :: tl ->
              if hash <> None then
                Error (Malformed "a data-model carries its schema clause once")
              else if well_formed <> None || lens_total <> None then
                Error (Malformed "the schema clause is written before the claim citations")
              else (
                match bare_hash spelling with
                | Error _ as error -> error
                | Ok hash -> go (Some hash) well_formed lens_total tl)
          | Csexp.List [ Csexp.Atom "well-formed"; Csexp.Atom claim ] :: tl ->
              if hash = None then
                Error (Malformed "the well-formed clause follows the schema clause")
              else if well_formed <> None then
                Error (Malformed "a data-model cites its well-formed claim once")
              else if lens_total <> None then
                Error (Malformed "the well-formed clause is written before lens-total")
              else go hash (Some claim) lens_total tl
          | Csexp.List [ Csexp.Atom "lens-total"; Csexp.Atom claim ] :: tl ->
              if hash = None then
                Error (Malformed "the lens-total clause follows the schema clause")
              else if lens_total <> None then
                Error (Malformed "a data-model cites its lens-total claim once")
              else go hash well_formed (Some claim) tl
          | Csexp.List (Csexp.Atom ("schema" | "well-formed" | "lens-total") :: _)
            :: _ ->
              Error
                (Malformed
                   "a clause is written as (schema <pin>), (well-formed <claim>) or (lens-total <claim>)")
          | _ :: _ ->
              Error
                (Malformed
                   "a data-model clause is (schema <pin>), (well-formed <claim>) or (lens-total <claim>)")
        in
        go None None None rest
  | Csexp.List (Csexp.Atom "data-model" :: _) ->
      Error (Malformed "a data-model is (data-model <name> ...)")
  | _ -> Error (Malformed "a data-model is a list")

let duplicate_name names =
  let rec go = function
    | left :: (right :: _ as rest) ->
        if String.equal left right then Some left else go rest
    | _ -> None
  in
  go (List.sort String.compare names)

let of_csexp = function
  | Csexp.Atom _ -> Error (Malformed "the book root is a list of forms")
  | Csexp.List forms ->
      let rec go acc = function
        | [] -> (
            match duplicate_name (List.map (fun (pin : pin) -> pin.name) acc) with
            | Some name -> Error (Malformed (Printf.sprintf "the pin %S repeats" name))
            | None -> Ok (List.rev acc))
        | form :: tl -> (
            match form with
            | Csexp.List (Csexp.Atom "data-model" :: _) -> (
                match pin_of_form form with
                | Error _ as error -> error
                | Ok pin -> go (pin :: acc) tl)
            | Csexp.List _ | Csexp.Atom _ ->
                if nested_data_model form then
                  Error (Malformed "a (data-model ...) form sits below the book root")
                else go acc tl)
      in
      go [] forms

(* [check pins registered] compares each pin with the schema registered under
   the same name. A pin with no claims is accepted: the missing-claim warning
   belongs to the Borge lint rule. *)
let check pins registered =
  let registered_names = List.map fst registered in
  let pin_names = List.map (fun (pin : pin) -> pin.name) pins in
  match duplicate_name pin_names with
  | Some name -> Error (Malformed (Printf.sprintf "the pin list repeats %S" name))
  | None -> (
      match duplicate_name registered_names with
      | Some name ->
          Error (Malformed (Printf.sprintf "the registered list repeats %S" name))
      | None ->
          let rec go = function
            | [] -> Ok ()
            | (pin : pin) :: rest -> (
                match List.assoc_opt pin.name registered with
                | None ->
                    Error
                      (Drift { name = pin.name; pinned = pin.hash; registered = "" })
                | Some schema ->
                    let registered_hash = schema_hash schema in
                    if String.equal pin.hash registered_hash then go rest
                    else
                      Error
                        (Drift
                           {
                             name = pin.name;
                             pinned = pin.hash;
                             registered = registered_hash;
                           }))
          in
          go pins)
