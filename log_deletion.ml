(* Midden.Log_deletion (spec.midden.borg.log#log/deletion): tombstones and
   real excision for :personal fields.

   Two different operations, priced differently.

   Ordinary delete is a commit with head = None. The entity's chain keeps
   growing, every earlier row keeps its seq and its chain hash, and the
   values table is untouched: values are shared by hash, so a delete never
   removes a row another entity may also point at.

   Excision is crypto-shredding. A schema marks a field :personal; the
   field's payload is sealed under a per-author key held in a ring that
   lives outside the values table. Destroying the author's key makes every
   payload sealed under it unreadable, while the commit rows, the shared
   non-personal values and the fact of the excision itself all stay in the
   log: [excise] appends a tombstone whose reason records the event.

   The ring keeps retired key versions so rotation does not orphan older
   payloads; destroying the key destroys all versions at once.

   The envelope below is a SHA-256 keystream plus an HMAC-SHA256 tag over
   (key id, nonce, entity, field, ciphertext). It is a pure reference
   envelope, not a replacement for a real AEAD: the property it makes
   testable is that a payload is unreadable without the key material and
   that the tag refuses a tampered or swapped envelope. *)

type error =
  | Malformed of string
  | Unknown_author of string
  | Key_destroyed of string
  | Unknown_key of { author : string; key_id : string }
  | Unreadable of { author : string; key_id : string }
  | Bad_envelope of string
  | Stale_seq of { entity : string; have : int; got : int }
  | No_such_field of { entity : string; field : string }

let string_of_error = function
  | Malformed detail -> Printf.sprintf "malformed deletion: %s" detail
  | Unknown_author author ->
      Printf.sprintf "no key ring for author %S" author
  | Key_destroyed author ->
      Printf.sprintf "the key ring of author %S is destroyed" author
  | Unknown_key { author; key_id } ->
      Printf.sprintf "author %S has no key version %S" author key_id
  | Unreadable { author; key_id } ->
      Printf.sprintf "payload sealed under destroyed key %S of author %S"
        key_id author
  | Bad_envelope detail -> Printf.sprintf "personal envelope refused: %s" detail
  | Stale_seq { entity; have; got } ->
      Printf.sprintf "commit for %S needs a seq greater than %d, got %d" entity
        have got
  | No_such_field { entity; field } ->
      Printf.sprintf "no personal field %S on entity %S" field entity

(* ---------------------------------------------------------------- *)
(* SHA-256 primitives: a keystream and an HMAC tag, nothing else.     *)
(* ---------------------------------------------------------------- *)

let sha256_raw s = Digestif.SHA256.(to_raw_string (digest_string s))
let sha256_hex s = Digestif.SHA256.(to_hex (digest_string s))

let block = 64
let ipad = 0x36
let opad = 0x5c

let padded_key ~pad secret =
  let secret =
    if String.length secret > block then sha256_raw secret else secret
  in
  let out = Bytes.make block (Char.chr pad) in
  String.iteri
    (fun i c -> Bytes.set out i (Char.chr (Char.code c lxor pad)))
    secret;
  Bytes.to_string out

(* HMAC-SHA256, written out so the module depends on digestif's raw digest
   only, not on a second hashing surface. *)
let hmac ~secret message =
  sha256_raw (padded_key ~pad:opad secret ^ sha256_raw (padded_key ~pad:ipad secret ^ message))

let xor_bytes a b =
  if String.length a <> String.length b then
    invalid_arg "Midden.Log_deletion.xor_bytes: length mismatch";
  String.init (String.length a) (fun i ->
      Char.chr (Char.code a.[i] lxor Char.code b.[i]))

let keystream ~secret ~nonce length =
  let out = Buffer.create (length + block) in
  let rec go counter =
    if Buffer.length out < length then begin
      Buffer.add_string out (hmac ~secret (nonce ^ "\x00" ^ string_of_int counter));
      go (counter + 1)
    end
  in
  go 0;
  String.sub (Buffer.contents out) 0 length

let crypt ~secret ~nonce text =
  xor_bytes text (keystream ~secret ~nonce (String.length text))

let hex_of_bytes s =
  let out = Buffer.create (2 * String.length s) in
  String.iter (fun c -> Buffer.add_string out (Printf.sprintf "%02x" (Char.code c))) s;
  Buffer.contents out

let byte_of_nibble = function
  | '0' .. '9' as c -> Char.code c - Char.code '0'
  | 'a' .. 'f' as c -> Char.code c - Char.code 'a' + 10
  | _ -> -1

let bytes_of_hex value =
  let len = String.length value in
  if len mod 2 <> 0 then None
  else
    let out = Bytes.create (len / 2) in
    let rec go i =
      if i >= len then Some (Bytes.to_string out)
      else
        let hi = byte_of_nibble value.[i] in
        let lo = byte_of_nibble value.[i + 1] in
        if hi < 0 || lo < 0 then None
        else begin
          Bytes.set out (i / 2) (Char.chr ((hi * 16) + lo));
          go (i + 2)
        end
    in
    go 0

(* ---------------------------------------------------------------- *)
(* The per-author key ring, held outside the values table.           *)
(* ---------------------------------------------------------------- *)

type key = { id : string; secret : string; uses : int }

type entry = { destroyed : bool; keys : key list } (* newest first *)

type ring = (string * entry) list

let secrets_from_entropy () =
  let state = Random.State.make_self_init () in
  (* The clock salt keeps two rings minted in the same process distinct
     even if the platform entropy source is unavailable. *)
  let salt = Printf.sprintf "%.17g" (Sys.time ()) in
  String.init 32 (fun _ -> Char.chr (Random.State.int state 256)) ^ salt

let fresh_secret ?secret () =
  match secret with Some material -> material | None -> secrets_from_entropy ()

let entry_of_ring ring author =
  match List.assoc_opt author ring with
  | Some entry -> Some entry
  | None -> None

(* ---------------------------------------------------------------- *)
(* The deletion state: commits, shared values, personal envelopes.   *)
(* ---------------------------------------------------------------- *)

type t = {
  commits : Log_commits.t list; (* oldest first *)
  values : (string * string) list; (* sha256 of exact bytes -> bytes *)
  personal : ((string * string) * (string * string)) list;
      (* (entity, field) -> (author, envelope hash) *)
  ring : ring;
  shredded : string list; (* authors whose key ring was destroyed *)
  excisions : (string * string) list; (* author, key id, oldest first *)
}

let empty =
  { commits = []; values = []; personal = []; ring = []; shredded = []; excisions = [] }

let commits t = t.commits
let values t = List.map fst t.values

let is_destroyed t author = List.mem author t.shredded

let authors t =
  List.sort String.compare (List.map fst t.ring)

let key_ids t author =
  match entry_of_ring t.ring author with
  | None -> []
  | Some entry ->
      if entry.destroyed then [] else List.map (fun key -> key.id) entry.keys

(* A tombstone or an excision row is an ordinary commit whose head is None;
   the chain still covers every content field, so the row is addressed like
   any other. [prev_chain] is the chain of the immediately preceding commit
   in the global log, matching Midden.Log_commits (#log/commits). *)
let last_chain t =
  List.fold_left
    (fun _ (commit : Log_commits.t) -> Some commit.Log_commits.chain)
    None t.commits

let last_seq t =
  List.fold_left
    (fun acc (commit : Log_commits.t) -> max acc commit.Log_commits.seq)
    0 t.commits

type spec = {
  seq : int;
  entity : string;
  prev : string option;
  schema : string option;
  author : string;
  actor : string option;
  reason : string option;
  tx : string;
  at : string;
}

let validate_spec spec =
  if spec.entity = "" then Error (Malformed "commit spec field \"entity\" is empty")
  else if spec.author = "" then Error (Malformed "commit spec field \"author\" is empty")
  else if spec.tx = "" then Error (Malformed "commit spec field \"tx\" is empty")
  else if spec.at = "" then Error (Malformed "commit spec field \"at\" is empty")
  else Ok ()

let commit_with_head t spec head =
  let prev_chain = last_chain t in
  let chain =
    Log_commits.chain_hash ~prev_chain ~entity:spec.entity ~prev:spec.prev
      ~head ~schema:spec.schema ~author:spec.author ~actor:spec.actor
      ~reason:spec.reason ~tx:spec.tx ~at:spec.at
  in
  {
    Log_commits.seq = spec.seq;
    entity = spec.entity;
    prev = spec.prev;
    head;
    schema = spec.schema;
    author = spec.author;
    actor = spec.actor;
    reason = spec.reason;
    tx = spec.tx;
    at = spec.at;
    chain;
  }

(* An ordinary delete. The caller names the entity's current head in
   [spec.prev]; [spec.seq] must be > 0 and strictly exceed the global log's
   last assigned seq. The row it appends carries head = None and every
   earlier commit, its seq and its chain hash, is left exactly as it was. *)
let tombstone t spec =
  match validate_spec spec with
  | Error _ as error -> error
  | Ok () ->
      let have = last_seq t in
      if spec.seq <= have then Error (Stale_seq { entity = spec.entity; have; got = spec.seq })
      else Ok { t with commits = t.commits @ [ commit_with_head t spec None ] }

(* ---------------------------------------------------------------- *)
(* Shared values: the tombstone and the excision never touch a row.  *)
(* ---------------------------------------------------------------- *)

let put_value t bytes =
  let hash = sha256_hex bytes in
  if List.mem_assoc hash t.values then (hash, t)
  else (hash, { t with values = (hash, bytes) :: t.values })

let get_value t hash = List.assoc_opt hash t.values


(* ---------------------------------------------------------------- *)
(* Sealing and opening a :personal payload.                          *)
(* ---------------------------------------------------------------- *)

let magic = "midden-personal-v1"

let tag ~secret ~key_id ~nonce ~entity ~field ciphertext =
  hmac ~secret
    (String.concat "\x00" [ magic; key_id; nonce; entity; field; ciphertext ])

let seal t ~author ~entity ~field plaintext =
  match entry_of_ring t.ring author with
  | None -> Error (Unknown_author author)
  | Some entry when entry.destroyed -> Error (Key_destroyed author)
  | Some { destroyed = _; keys = [] } -> Error (Unknown_author author)
  | Some { destroyed = _; keys = key :: rest } ->
      let nonce = Printf.sprintf "%08x" key.uses in
      let ciphertext = crypt ~secret:key.secret ~nonce plaintext in
      let envelope =
        String.concat ":"
          [
            magic;
            hex_of_bytes author;
            key.id;
            nonce;
            hex_of_bytes ciphertext;
            hex_of_bytes
              (tag ~secret:key.secret ~key_id:key.id ~nonce ~entity ~field ciphertext);
          ]
      in
      let hash, t = put_value t envelope in
      let personal =
        ((entity, field), (author, hash)) :: List.remove_assoc (entity, field) t.personal
      in
      let ring = (author, { destroyed = false; keys = { key with uses = key.uses + 1 } :: rest }) :: List.remove_assoc author t.ring in
      Ok (hash, { t with personal; ring })

let parse_envelope envelope =
  match String.split_on_char ':' envelope with
  | [ kind; author_hex; key_id; nonce; ciphertext; tag_hex ]
    when String.equal kind magic && key_id <> "" && nonce <> "" -> (
      match (bytes_of_hex author_hex, bytes_of_hex ciphertext, bytes_of_hex tag_hex) with
      | Some author, Some ciphertext, Some tag ->
          Ok (author, key_id, nonce, ciphertext, tag)
      | _ -> Error (Bad_envelope "the envelope is not lowercase hex"))
  | _ -> Error (Bad_envelope "the envelope is not a midden-personal-v1 envelope")

(* Reading a personal payload after the author's key is gone is exactly
   what crypto-shredding means: the row is still there, the bytes are not
   recoverable. *)
let open_envelope t ~entity ~field ~envelope =
  match parse_envelope envelope with
  | Error _ as error -> error
  | Ok (author, key_id, nonce, ciphertext, expected) -> (
      match entry_of_ring t.ring author with
      | None -> Error (Unknown_key { author; key_id })
      | Some entry when entry.destroyed ->
          Error (Unreadable { author; key_id })
      | Some entry -> (
          match List.find_opt (fun key -> String.equal key.id key_id) entry.keys with
          | None -> Error (Unknown_key { author; key_id })
          | Some key ->
              let actual =
                tag ~secret:key.secret ~key_id ~nonce ~entity ~field ciphertext
              in
              if String.equal actual expected then
                Ok (crypt ~secret:key.secret ~nonce ciphertext)
              else
                Error
                  (Bad_envelope
                     "the envelope tag does not cover this entity and field")))

let open_ t ~entity ~field =
  match List.assoc_opt (entity, field) t.personal with
  | None -> Error (No_such_field { entity; field })
  | Some (_author, hash) -> (
      match get_value t hash with
      | None -> Error (Bad_envelope "the sealed payload is missing from the values table")
      | Some envelope -> open_envelope t ~entity ~field ~envelope)

(* ---------------------------------------------------------------- *)
(* The ring: mint, rotate, destroy.                                  *)
(* ---------------------------------------------------------------- *)

let mint ?secret t author =
  if author = "" then Error (Malformed "author cannot be empty")
  else
    match entry_of_ring t.ring author with
    | Some _ -> Error (Malformed (Printf.sprintf "author %S already has a key ring" author))
    | None ->
        let key = { id = "1"; secret = fresh_secret ?secret (); uses = 0 } in
        Ok { t with ring = (author, { destroyed = false; keys = [ key ] }) :: t.ring }

let rotate ?secret t author =
  match entry_of_ring t.ring author with
  | None -> Error (Unknown_author author)
  | Some entry when entry.destroyed -> Error (Key_destroyed author)
  | Some entry ->
      let id = string_of_int (List.length entry.keys + 1) in
      let key = { id; secret = fresh_secret ?secret (); uses = 0 } in
      Ok
        { t with
          ring =
            (author, { destroyed = false; keys = key :: entry.keys })
            :: List.remove_assoc author t.ring;
        }

let contains_substring ~needle haystack =
  let n = String.length needle and h = String.length haystack in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

(* Crypto-shredding: every version of the author's key material is gone
   from the ring, so every payload sealed under any of them is unreadable
   while the rows that hold them stay in place. All destroyed key versions
   are recorded in oldest-first order. *)
let destroy t author =
  match entry_of_ring t.ring author with
  | None -> Error (Unknown_author author)
  | Some { destroyed = true; _ } -> Ok t
  | Some entry ->
      let shredded = if List.mem author t.shredded then t.shredded else t.shredded @ [ author ] in
      let destroyed_records =
        List.map (fun key -> (author, key.id)) (List.rev entry.keys)
      in
      Ok
        {
          t with
          ring = (author, { destroyed = true; keys = [] }) :: List.remove_assoc author t.ring;
          shredded;
          excisions = t.excisions @ destroyed_records;
        }

(* Excision: destroy the author's key and record the event as a visible
   tombstone in the log. Earlier rows, their seq and their chain hashes are
   untouched, and the values table keeps every shared row. Validation runs
   before destroying any key material so a rejected excision leaves the ring
   intact. *)
let excise t spec =
  match validate_spec spec with
  | Error _ as error -> error
  | Ok () -> (
      match entry_of_ring t.ring spec.author with
      | None -> Error (Unknown_author spec.author)
      | Some { destroyed = true; _ } -> Error (Key_destroyed spec.author)
      | Some _ -> (
          let have = last_seq t in
          if spec.seq <= have then
            Error (Stale_seq { entity = spec.entity; have; got = spec.seq })
          else
            match destroy t spec.author with
            | Error _ as error -> error
            | Ok destroyed ->
                let reason =
                  match spec.reason with
                  | Some "" | None ->
                      Some (Printf.sprintf "excise: destroyed the key ring of %s" spec.author)
                  | Some r ->
                      if contains_substring ~needle:spec.author r then Some r
                      else Some (Printf.sprintf "excised %s: %s" spec.author r)
                in
                Ok
                  {
                    destroyed with
                    commits =
                      destroyed.commits
                      @ [ commit_with_head destroyed { spec with reason } None ];
                  }))

let excisions t = t.excisions
