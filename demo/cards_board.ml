(* Midden demo: a board of cards on the Midden stack
   (acceptance.borg#acceptance/milestones, M1).

   M1 asks for one small application that shows, end to end and under
   test, what the library promises: cards written as canonical documents
   under a declared schema, a version 2 read through a lens without
   rewriting a row, projections folded from the log, rebuild-and-swap
   behind a stable name, a join over two projections, a retractable count
   per lane, and a :personal field that reaches no projection table.

   This module carries that application's decisions in memory. The
   Postgres store, the durable log and the htmx pages sit on top of it;
   keeping the decisions pure is what lets the acceptance suite run the
   whole board without a database. *)

open Midden

module StringMap = Map.Make (String)

type t = {
  ordering : Log_ordering.t;
  values : Values.t;
  schemas : (string * Schema.schema) list;
}

type commit = Log_commits.t

type error =
  | Conflict of string option
  | Unknown_schema of string
  | Bad_schema of string
  | Bad_document of string
  | Missing_card of string

let string_of_error = function
  | Conflict None -> "conflict: the card has no current head"
  | Conflict (Some head) -> Printf.sprintf "conflict: the card is at %s" head
  | Unknown_schema hash -> Printf.sprintf "no registered schema %s" hash
  | Bad_schema detail -> Printf.sprintf "schema refused: %s" detail
  | Bad_document detail -> Printf.sprintf "document refused: %s" detail
  | Missing_card entity -> Printf.sprintf "no card %s" entity

let empty = { ordering = Log_ordering.empty; values = Values.empty; schemas = [] }

let schema_of_hash t hash = List.assoc_opt hash t.schemas

let schema_name t hash =
  match schema_of_hash t hash with
  | None -> None
  | Some (schema : Schema.schema) -> Some schema.Schema.name

let schema_by_version t name version =
  List.find_opt
    (fun (_, (schema : Schema.schema)) ->
      String.equal schema.Schema.name name && schema.Schema.version = version)
    t.schemas

(* The highest registered version of a schema: what a read through the
   lens chain aims at. *)
let latest_version t name =
  List.fold_left
    (fun best (_, (schema : Schema.schema)) ->
      if String.equal schema.Schema.name name then max best schema.Schema.version
      else best)
    0 t.schemas

(* Registration validates the lens against the version it evolves from, so
   a v2 that cannot be reached from v1 is refused before it is stored.
   Schemas are values: the hash a commit names is the content address of
   the canonical schema form. *)
let register t (form : Csexp.t) =
  match Schema.of_csexp form with
  | Error error -> Error (Bad_schema (Schema.string_of_error error))
  | Ok schema ->
      let duplicate =
        schema_by_version t schema.Schema.name schema.Schema.version <> None
      in
      let check =
        if duplicate then
          Error
            (Bad_schema
               (Printf.sprintf "schema %S version %d is already registered"
                  schema.Schema.name schema.Schema.version))
        else
          match Schema.lens_of_schema schema with
          | None -> Ok ()
          | Some (previous, _) -> (
              match schema_by_version t schema.Schema.name previous with
              | None ->
                  Error
                    (Bad_schema
                       (Printf.sprintf "schema %S version %d is not registered"
                          schema.Schema.name previous))
              | Some (_, source) -> (
                  match Schema.lens_total source schema with
                  | Ok () -> Ok ()
                  | Error error ->
                      Error (Bad_schema (Schema.string_of_error error))))
      in
      (match check with
      | Error _ as error -> error
      | Ok () ->
          let hash, values =
            Values.add t.values Values.Schema
              (Bytes.of_string (Csexp.encode (Schema.to_csexp schema)))
          in
          Ok (hash, { t with values; schemas = (hash, schema) :: t.schemas }))


let commits t = Log_ordering.commits t.ordering

let commit_of_write seq (write : Log_ordering.write) =
  {
    Log_commits.seq;
    entity = write.Log_ordering.entity;
    prev = write.Log_ordering.prev;
    head = write.Log_ordering.head;
    schema = write.Log_ordering.schema;
    author = write.Log_ordering.author;
    actor = write.Log_ordering.actor;
    reason = write.Log_ordering.reason;
    tx = write.Log_ordering.tx;
    at = write.Log_ordering.at;
    chain = write.Log_ordering.chain;
  }

let last_chain t =
  match List.rev (commits t) with
  | [] -> None
  | (_, write) :: _ -> Some write.Log_ordering.chain

(* One write: validate the document, store its value, chain the commit and
   append it. A stale [prev] is refused with the current head, untouched. *)
let write t ~entity ~prev ~schema_hash ~author ?actor ?reason ~tx ~at
    (document : Csexp.t) =
  match schema_of_hash t schema_hash with
  | None -> Error (Unknown_schema schema_hash)
  | Some schema -> (
      match Schema.validate_document schema document with
      | Error error -> Error (Bad_document (Schema.string_of_error error))
      | Ok document ->
          let head, values =
            Values.add t.values Values.Doc
              (Bytes.of_string (Csexp.encode document))
          in
          let schema = Some schema_hash in
          let head = Some head in
          let prev_chain = last_chain t in
          let chain =
            Log_commits.chain_hash ~prev_chain ~entity ~prev ~head ~schema ~author
              ~actor ~reason ~tx ~at
          in
          let record =
            {
              Log_ordering.entity;
              prev;
              head;
              schema;
              author;
              actor;
              reason;
              tx;
              at;
              chain;
            }
          in
          (match Log_ordering.append t.ordering record with
          | Error (Log_ordering.Conflict current) -> Error (Conflict current)
          | Ok (seq, ordering) ->
              Ok (commit_of_write seq record, { t with ordering; values })))

let commits_of t entity =
  List.filter
    (fun (_, (write : Log_ordering.write)) ->
      String.equal write.Log_ordering.entity entity)
    (commits t)

let history t entity =
  List.map (fun (seq, write) -> commit_of_write seq write) (commits_of t entity)

(* A document value read back through its content address. *)
let document_of_hash t hash =
  match Values.get t.values hash with
  | Some (Values.Doc, bytes) -> (
      match Csexp.decode (Bytes.to_string bytes) with
      | Ok document -> Some document
      | Error _ -> None)
  | Some _ | None -> None

(* Read-time migration: walk the lens chain from the document's own version
   to [version]. No row is rewritten, so a v1 document answers a v2 read. *)
let rec walk t (schema : Schema.schema) document version =
  if schema.Schema.version = version then Ok document
  else if schema.Schema.version > version then
    Error
      (Bad_document
         (Printf.sprintf "no lens from version %d down to %d"
            schema.Schema.version version))
  else
    match schema_by_version t schema.Schema.name (schema.Schema.version + 1) with
    | None ->
        Error
          (Bad_document
             (Printf.sprintf "schema %S has no version %d" schema.Schema.name
                (schema.Schema.version + 1)))
    | Some (_, next) -> (
        match Schema.apply_lens schema next document with
        | Error error -> Error (Bad_document (Schema.string_of_error error))
        | Ok document -> walk t next document version)

(* The head commit of an entity, or None for a deleted card. *)
let head_commit t entity =
  match List.rev (commits_of t entity) with
  | [] -> None
  | (seq, write) :: _ -> Some (commit_of_write seq write)

let read t ~entity =
  match head_commit t entity with
  | None -> None
  | Some commit -> (
      match commit.Log_commits.head with
      | None -> None
      | Some hash -> (
          match document_of_hash t hash with
          | None -> None
          | Some document -> Some (commit, document)))

let read_as t ~entity ~version =
  match read t ~entity with
  | None -> Error (Missing_card entity)
  | Some (commit, document) -> (
      match commit.Log_commits.schema with
      | None -> Error (Missing_card entity)
      | Some hash -> (
          match schema_of_hash t hash with
          | None -> Error (Unknown_schema hash)
          | Some schema -> walk t schema document version))

(* Heads are a derived index: rebuild them by folding the commits by seq. *)
let heads t =
  let head_of_write seq (write : Log_ordering.write) =
    {
      Log_refs.entity = write.Log_ordering.entity;
      head = write.Log_ordering.head;
      schema = write.Log_ordering.schema;
      seq;
    }
  in
  match
    Log_refs.rebuild
      (List.map (fun (seq, write) -> head_of_write seq write) (commits t))
  with
  | Ok refs -> refs
  | Error _ -> Log_refs.empty

let field_value (document : Csexp.t) key =
  match document with
  | Csexp.List entries ->
      let rec go = function
        | [] -> None
        | Csexp.List [ Csexp.Atom name; value ] :: rest ->
            if String.equal name key then Some value else go rest
        | _ :: rest -> go rest
      in
      go entries
  | Csexp.Atom _ -> None

(* A missing or non-atom cell reads as the empty string / zero: the row
   builder never fails on a document the schema validator accepted. *)
let text_of = function
  | Some (Csexp.Atom atom) -> atom
  | Some (Csexp.List _) | None -> ""

let int_of = function
  | Some (Csexp.Atom atom) -> Option.value (int_of_string_opt atom) ~default:0
  | Some (Csexp.List _) | None -> 0

let compare_order cmp order =
  match cmp with
  | Declarative.Eq -> order = 0
  | Declarative.Ne -> order <> 0
  | Declarative.Lt -> order < 0
  | Declarative.Le -> order <= 0
  | Declarative.Gt -> order > 0
  | Declarative.Ge -> order >= 0

(* The declarative where clause, evaluated over a projected row. The form
   was validated by Declarative.of_csexp; this is the M1 evaluator over the
   row's own typed cells. *)
let rec holds predicate (row : Projection.row) =
  match predicate with
  | Declarative.Compare (field, cmp, literal) -> (
      match (List.assoc_opt field row, literal) with
      | Some (Projection.Text value), Declarative.Str expected ->
          compare_order cmp (String.compare value expected)
      | Some (Projection.Int value), Declarative.Int expected ->
          compare_order cmp (Int.compare value expected)
      | Some (Projection.Bool value), Declarative.Bool expected ->
          compare_order cmp (Bool.compare value expected)
      | Some Projection.Null, Declarative.Null -> cmp = Declarative.Eq
      | _ -> false)
  | Declarative.Not inner -> not (holds inner row)
  | Declarative.And predicates ->
      List.for_all (fun one -> holds one row) predicates
  | Declarative.Or predicates ->
      List.exists (fun one -> holds one row) predicates

let keep where row =
  match where with None -> true | Some where -> holds where row

(* A card row, read through the lens chain to the latest card version. *)
let row_of_document entity document =
  [
    ("entity", Projection.Text entity);
    ("name", Projection.Text (text_of (field_value document "name")));
    ("lane", Projection.Text (text_of (field_value document "lane")));
    ("priority", Projection.Int (int_of (field_value document "priority")));
    ("status", Projection.Text (text_of (field_value document "status")));
  ]

let card_row t entity =
  match head_commit t entity with
  | None -> None
  | Some commit -> (
      match commit.Log_commits.schema with
      | None -> None
      | Some hash -> (
          match schema_name t hash with
          | Some "card" -> (
              match read_as t ~entity ~version:(latest_version t "card") with
              | Ok document -> Some (row_of_document entity document)
              | Error _ -> None)
          | _ -> None))

let apply table ops =
  match Projection.apply table ops with
  | Ok table -> table
  | Error _ -> table

let upsert table key row = apply table [ Projection.Upsert (key, row) ]
let delete table key = apply table [ Projection.Delete key ]

(* The cards projection: one row per live card, read through the lens chain,
   filtered by the declarative where clause. *)
let cards ?where t =
  List.fold_left
    (fun table (_, (write : Log_ordering.write)) ->
      let entity = write.Log_ordering.entity in
      match card_row t entity with
      | None -> delete table entity
      | Some row -> if keep where row then upsert table entity row else delete table entity)
    Projection.empty (commits t)

let bump table lane delta =
  match Projection.get table lane with
  | None ->
      upsert table lane
        [ ("lane", Projection.Text lane); ("count", Projection.Int delta) ]
  | Some _ -> apply table [ Projection.Add { key = lane; column = "count"; delta } ]

(* The retractable aggregate: a row per lane with a count, maintained by Add
   and Subtract as cards move lanes, so moving a card is two ops and a
   rebuild lands on the same rows. *)
let lane_counts ?where t =
  let version = latest_version t "card" in
  let step (lanes, table) (_, (write : Log_ordering.write)) =
    let entity = write.Log_ordering.entity in
    match write.Log_ordering.head with
    | None -> (
        match StringMap.find_opt entity lanes with
        | None -> (lanes, table)
        | Some lane ->
            (StringMap.remove entity lanes, bump table lane (-1)))
    | Some _ -> (
        match read_as t ~entity ~version with
        | Error _ -> (lanes, table)
        | Ok document ->
            let row = row_of_document entity document in
            let lane = text_of (field_value document "lane") in
            let previous = StringMap.find_opt entity lanes in
            if not (keep where row) then (
              (* A card that stopped qualifying is retracted from the lane it
                 was counted in, exactly as a lane move retracts it. *)
              match previous with
              | None -> (lanes, table)
              | Some previous ->
                  (StringMap.remove entity lanes, bump table previous (-1)))
            else (
              match previous with
              | Some same when String.equal same lane -> (lanes, table)
              | Some previous ->
                  (StringMap.add entity lane lanes, bump (bump table previous (-1)) lane 1)
              | None -> (StringMap.add entity lane lanes, bump table lane 1)))
  in
  snd (List.fold_left step (StringMap.empty, Projection.empty) (commits t))

let merge_rows left right =
  List.fold_left
    (fun acc (name, value) ->
      if List.mem_assoc name acc then acc else acc @ [ (name, value) ])
    left right

(* A join view over two projections, keyed by lane. It is computed from the
   live tables, so a rebuild-and-swap of either side is visible here
   without recreating anything. *)
let join left right =
  let right_rows = Projection.fold right in
  List.filter_map
    (fun (key, left_row) ->
      match List.assoc_opt key right_rows with
      | None -> None
      | Some right_row -> Some (key, merge_rows left_row right_row))
    (Projection.fold left)

let of_rows rows =
  apply Projection.empty
    (List.map (fun (key, row) -> Projection.Upsert (key, row)) rows)

(* Registering a schema creates its default view with typed columns and no
   projection code: the plan is derived from the schema form alone. *)
let default_view t hash =
  match schema_of_hash t hash with
  | None -> Error (Unknown_schema hash)
  | Some schema -> (
      match Default_views.column_plan schema with
      | Ok columns -> Ok columns
      | Error error -> Error (Bad_schema (Default_views.string_of_error error)))

(* Replay the log through a projection program, one commit at a time. A
   refusal halts this replay at that seq: the table keeps the rows it had
   and health records the halt point. Other projections replay separately
   and are unaffected, and a fixed program rebuilds from seq 0. *)
let replay t ~program =
  let rec go table health = function
    | [] -> (table, health)
    | (seq, (write : Log_ordering.write)) :: rest -> (
        match program (commit_of_write seq write) table with
        | Ok table -> go table (Health.healthy seq) rest
        | Error detail ->
            (table, Health.fail health ~seq ~entity:write.Log_ordering.entity ~error:detail))
  in
  go Projection.empty (Health.healthy 0) (commits t)

(* A projection program that upserts one row per card. *)
let card_program t (commit : commit) table =
  match card_row t commit.Log_commits.entity with
  | None -> Ok table
  | Some row -> Ok (upsert table commit.Log_commits.entity row)
