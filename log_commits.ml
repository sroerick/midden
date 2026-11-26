(* Midden.Log_commits (spec.midden.borg.log#log/commits): the commit row
   and its content address.

   One append-only row per entity write. [chain_hash] is the content
   address of the log prefix up to that row: the sha256 of the previous
   commit's chain hash followed by the canonical record of this row's
   content fields, so a rewritten or reordered commit breaks every later
   hash visibly. [seq] is storage allocation, not content, and is not
   hashed. Allocating [seq] and checking [prev] against the entity head
   belong to log.ordering; this module neither allocates a sequence nor
   reads or writes Postgres.

   An absent optional field is the empty atom and is read back as [None],
   so the empty atom is never a stored value and no field distinguishes
   [Some ""] from [None]. *)

type t = {
  seq : int;
  entity : string;
  prev : string option;
  head : string option;
  schema : string option;
  author : string;
  actor : string option;
  reason : string option;
  tx : string;
  at : string;
  chain : string;
}

type error = Malformed of string | Bad_chain of string

let string_of_error = function
  | Malformed detail -> Printf.sprintf "malformed commit row: %s" detail
  | Bad_chain detail -> Printf.sprintf "commit chain mismatch: %s" detail

let atom_of_option = function
  | Some value -> Csexp.Atom value
  | None -> Csexp.Atom ""

(* The content fields, which are exactly what [chain_hash] covers. seq is
   absent on purpose: it is storage allocation, not content. *)
let content_fields ~entity ~prev ~head ~schema ~author ~actor ~reason ~tx ~at =
  [
    ("entity", Csexp.Atom entity);
    ("prev", atom_of_option prev);
    ("head", atom_of_option head);
    ("schema", atom_of_option schema);
    ("author", Csexp.Atom author);
    ("actor", atom_of_option actor);
    ("reason", atom_of_option reason);
    ("tx", Csexp.Atom tx);
    ("at", Csexp.Atom at);
  ]

(* [Record.canonical] imposes the byte-sorted key order the record layer
   defines and refuses a duplicate key; the field set here is fixed and
   distinct, so the refusal is unreachable. *)
let canonical_record fields =
  match Record.canonical fields with
  | Ok record -> record
  | Error _ -> assert false

let chain_hash ~prev_chain ~entity ~prev ~head ~schema ~author ~actor ~reason
    ~tx ~at =
  let prefix = match prev_chain with Some chain -> chain | None -> "" in
  let record =
    canonical_record
      (content_fields ~entity ~prev ~head ~schema ~author ~actor ~reason ~tx
         ~at)
  in
  Digestif.SHA256.(to_hex (digest_string (prefix ^ Csexp.encode record)))

let to_record commit =
  canonical_record
    (content_fields ~entity:commit.entity ~prev:commit.prev ~head:commit.head
       ~schema:commit.schema ~author:commit.author ~actor:commit.actor
       ~reason:commit.reason ~tx:commit.tx ~at:commit.at
    @ [
        ("seq", Record.integer commit.seq);
        ("chain", Csexp.Atom commit.chain);
      ])

let option_of_atom = function "" -> None | value -> Some value

(* A chain hash is exposed as 64 lowercase hex characters of sha256. *)
let is_chain_hash value =
  let is_lower_hex c =
    (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')
  in
  let rec all i =
    i >= String.length value || (is_lower_hex value.[i] && all (i + 1))
  in
  String.length value = 64 && all 0

let check_prev_chain = function
  | None -> Ok None
  | Some chain ->
      if is_chain_hash chain then Ok (Some chain)
      else
        Error
          (Malformed
             "prev_chain is neither absent nor 64 lowercase hex characters")

(* seq is canonical decimal: no sign, no leading zero. *)
let parse_seq atom =
  let len = String.length atom in
  let is_digit c = c >= '0' && c <= '9' in
  let rec all_digits i = i >= len || (is_digit atom.[i] && all_digits (i + 1)) in
  if len = 0 then Error (Malformed "field \"seq\" is empty")
  else if not (all_digits 0) then
    Error (Malformed (Printf.sprintf "seq %S is not canonical decimal" atom))
  else if len > 1 && atom.[0] = '0' then
    Error (Malformed (Printf.sprintf "seq %S is not canonical decimal" atom))
  else
    match int_of_string_opt atom with
    | None -> Error (Malformed (Printf.sprintf "seq %S does not fit in an int" atom))
    | Some seq -> Ok seq

(* The row's field names in canonical byte-sorted key order, which is the
   order [Record.canonical] writes and the only order [of_record] reads. *)
let expected_keys =
  [
    "actor";
    "at";
    "author";
    "chain";
    "entity";
    "head";
    "prev";
    "reason";
    "schema";
    "seq";
    "tx";
  ]

let read_fields record =
  match record with
  | Csexp.List elements ->
      let rec go wanted acc elements =
        match (wanted, elements) with
        | [], [] -> Ok (List.rev acc)
        | [], _ :: _ -> Error (Malformed "extra field in the commit row")
        | wanted :: _, [] ->
            Error (Malformed (Printf.sprintf "missing field %S" wanted))
        | wanted :: wanted_rest, element :: rest -> (
            match element with
            | Csexp.List [ Csexp.Atom key; Csexp.Atom value ]
              when String.equal key wanted ->
                go wanted_rest ((key, value) :: acc) rest
            | Csexp.List [ Csexp.Atom key; _ ] when String.equal key wanted ->
                Error (Malformed (Printf.sprintf "field %S is not an atom" key))
            | Csexp.List [ Csexp.Atom key; _ ] ->
                Error
                  (Malformed
                     (Printf.sprintf
                        "expected field %S in canonical order, found %S" wanted
                        key))
            | _ ->
                Error
                  (Malformed
                     (Printf.sprintf "expected field %S as a (key value) pair"
                        wanted)))
      in
      go expected_keys [] elements
  | Csexp.Atom _ -> Error (Malformed "a commit row is a record")

let ( let* ) result continue =
  match result with Ok value -> continue value | Error _ as error -> error

let of_record ~prev_chain record =
  match check_prev_chain prev_chain with
  | Error _ as error -> error
  | Ok prev_chain -> (
      match read_fields record with
      | Error _ as error -> error
      | Ok fields -> (
          let find key = List.assoc key fields in
          let optional key = option_of_atom (find key) in
          let required key =
            match find key with
            | "" -> Error (Malformed (Printf.sprintf "field %S is empty" key))
            | value -> Ok value
          in
          let* entity = required "entity" in
          let* author = required "author" in
          let* tx = required "tx" in
          let* at = required "at" in
          let* chain = required "chain" in
          let* seq = parse_seq (find "seq") in
          let prev = optional "prev" in
          let head = optional "head" in
          let schema = optional "schema" in
          let actor = optional "actor" in
          let reason = optional "reason" in
          let expected =
            chain_hash ~prev_chain ~entity ~prev ~head ~schema ~author ~actor
              ~reason ~tx ~at
          in
          if String.equal expected chain then
            Ok { seq; entity; prev; head; schema; author; actor; reason; tx; at; chain }
          else
            Error
              (Bad_chain
                 (Printf.sprintf "expected %s, found %s" expected chain))))
