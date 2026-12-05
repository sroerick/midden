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

type default_view_spec = {
  schema_hash : string;
  version : int;
  columns : Default_views.column list;
}

type default_view_snapshot = {
  schema_hash : string;
  version : int;
  columns : Default_views.column list;
  table : Projection.t;
}

type t = {
  ordering : Log_ordering.t;
  values : Values.t;
  schemas : (string * Schema.schema) list;
  default_views : default_view_spec Rebuild.t;
  default_view_tables : Projection.t StringMap.t;
}

type commit = Log_commits.t

type error =
  | Conflict of string option
  | Unknown_schema of string
  | Bad_schema of string
  | Bad_document of string
  | Missing_card of string
  | Personal_field of string
  | Projection_error of string
  | Refs_error of string
  | Rebuild_error of string

let string_of_error = function
  | Conflict None -> "conflict: the card has no current head"
  | Conflict (Some head) -> Printf.sprintf "conflict: the card is at %s" head
  | Unknown_schema hash -> Printf.sprintf "no registered schema %s" hash
  | Bad_schema detail -> Printf.sprintf "schema refused: %s" detail
  | Bad_document detail -> Printf.sprintf "document refused: %s" detail
  | Missing_card entity -> Printf.sprintf "no card %s" entity
  | Personal_field name ->
      Printf.sprintf "projection cannot read :personal field %S" name
  | Projection_error detail -> Printf.sprintf "projection failed: %s" detail
  | Refs_error detail -> Printf.sprintf "heads rebuild failed: %s" detail
  | Rebuild_error detail -> Printf.sprintf "rebuild failed: %s" detail

let empty =
  {
    ordering = Log_ordering.empty;
    values = Values.empty;
    schemas = [];
    default_views = Rebuild.empty;
    default_view_tables = StringMap.empty;
  }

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

let text_of = function
  | Some (Csexp.Atom atom) -> atom
  | Some (Csexp.List _) | None -> ""

let apply table ops =
  match Projection.apply table ops with
  | Ok table -> Ok table
  | Error error -> Error (Projection_error (Projection.string_of_error error))

let upsert table key row = apply table [ Projection.Upsert (key, row) ]
let delete table key = apply table [ Projection.Delete key ]

let of_rows rows =
  apply Projection.empty
    (List.map (fun (key, row) -> Projection.Upsert (key, row)) rows)

let atom_value_of_csexp (atom_typ : Schema.atom_type) (raw : Csexp.t) =
  match (atom_typ, raw) with
  | (Schema.String | Schema.Time | Schema.Bytes), Csexp.Atom s ->
      Ok (Projection.Text s)
  | Schema.Int, Csexp.Atom s -> (
      match int_of_string_opt s with
      | Some n -> Ok (Projection.Int n)
      | None -> Error (Bad_document (Printf.sprintf "invalid int value %S" s)))
  | Schema.Bool, Csexp.Atom "true" -> Ok (Projection.Bool true)
  | Schema.Bool, Csexp.Atom "false" -> Ok (Projection.Bool false)
  | Schema.Any, value -> Ok (Projection.Json (Csexp.encode value))
  | _, _ -> Error (Bad_document "document field value does not match schema type")

let projection_value_of_field (field : Schema.field) (raw : Csexp.t option) =
  match raw with
  | None ->
      if List.mem Schema.Optional field.Schema.modifiers then Ok Projection.Null
      else
        Error
          (Bad_document
             (Printf.sprintf "missing required field %S" field.Schema.name))
  | Some value -> (
      match field.Schema.typ with
      | Schema.Atom atom_typ -> atom_value_of_csexp atom_typ value
      | Schema.Ref _ -> (
          match value with
          | Csexp.Atom s -> Ok (Projection.Text s)
          | Csexp.List _ ->
              Error
                (Bad_document
                   (Printf.sprintf "ref field %S must be an atom"
                      field.Schema.name)))
      | Schema.List Schema.Any -> Ok (Projection.Json (Csexp.encode value))
      | Schema.List atom_typ -> (
          match value with
          | Csexp.List items ->
              let rec convert acc = function
                | [] -> Ok (Projection.Array (List.rev acc))
                | item :: rest -> (
                    match atom_value_of_csexp atom_typ item with
                    | Ok v -> convert (v :: acc) rest
                    | Error _ as err -> err)
              in
              convert [] items
          | Csexp.Atom _ ->
              Error
                (Bad_document
                   (Printf.sprintf "list field %S must be a list"
                      field.Schema.name))))

(* Project every non-personal field of [schema] in declaration order.
   Personal fields are omitted structurally via [Personal.projectable], so
   no projection table can carry them by accident. *)
let project_fields (schema : Schema.schema) (document : Csexp.t) =
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | (field : Schema.field) :: rest -> (
        match Personal.projectable schema field.Schema.name with
        | Error (Personal.Personal_field _) -> go acc rest
        | Ok () -> (
            match
              projection_value_of_field field
                (field_value document field.Schema.name)
            with
            | Error _ as err -> err
            | Ok value -> go ((field.Schema.name, value) :: acc) rest))
  in
  go [] schema.Schema.fields

let project_row (schema : Schema.schema) ~entity (document : Csexp.t) =
  match project_fields schema document with
  | Error _ as err -> err
  | Ok fields -> Ok (("entity", Projection.Text entity) :: fields)

let default_row_of_commit (schema : Schema.schema)
    (columns : Default_views.column list) (commit : commit) (document : Csexp.t)
    =
  match project_fields schema document with
  | Error _ as err -> err
  | Ok fields ->
      let row =
        fields
        @ [
            ("entity", Projection.Text commit.Log_commits.entity);
            ("seq", Projection.Int commit.Log_commits.seq);
            ("author", Projection.Text commit.Log_commits.author);
            ("at", Projection.Text commit.Log_commits.at);
          ]
      in
      let planned =
        List.map (fun (c : Default_views.column) -> c.Default_views.name) columns
      in
      let actual = List.map fst row in
      if actual = planned then Ok row
      else
        Error
          (Bad_schema
             "default view row columns do not match Default_views.column_plan")

(* Decode a single commit's document at its committed [head] and [schema],
   upgraded through the lens chain to [version]. Never reads the entity's
   final head. *)
let decode_commit_as t ~schema_name:expected_name ~version ~head ~schema =
  match (head, schema) with
  | None, _ -> Ok `Tombstone
  | Some _, None ->
      Error (Bad_document "commit carries a head hash without a schema hash")
  | Some head_hash, Some schema_hash -> (
      match schema_of_hash t schema_hash with
      | None -> Error (Unknown_schema schema_hash)
      | Some (write_schema : Schema.schema) ->
          if not (String.equal write_schema.Schema.name expected_name) then
            Ok `Other_schema
          else if write_schema.Schema.version > version then Ok `Newer_version
          else
            match document_of_hash t head_hash with
            | None ->
                Error
                  (Bad_document
                     (Printf.sprintf "missing document value %s" head_hash))
            | Some document -> (
                match walk t write_schema document version with
                | Error _ as err -> err
                | Ok upgraded -> (
                    match schema_by_version t expected_name version with
                    | None ->
                        Error
                          (Bad_schema
                             (Printf.sprintf
                                "schema %S version %d is not registered"
                                expected_name version))
                    | Some (_, target_schema) ->
                        Ok (`Doc (target_schema, upgraded)))))

let apply_default_view_commit t (schema : Schema.schema)
    (columns : Default_views.column list) table (commit : commit) =
  match
    decode_commit_as t ~schema_name:schema.Schema.name
      ~version:schema.Schema.version ~head:commit.Log_commits.head
      ~schema:commit.Log_commits.schema
  with
  | Error _ as err -> err
  | Ok `Other_schema | Ok `Newer_version -> Ok table
  | Ok `Tombstone -> delete table commit.Log_commits.entity
  | Ok (`Doc (target_schema, document)) -> (
      match default_row_of_commit target_schema columns commit document with
      | Error _ as err -> err
      | Ok row -> upsert table commit.Log_commits.entity row)

let build_default_view_table t (schema : Schema.schema)
    (columns : Default_views.column list) =
  List.fold_left
    (fun acc (seq, write) ->
      match acc with
      | Error _ as err -> err
      | Ok table ->
          apply_default_view_commit t schema columns table
            (commit_of_write seq write))
    (Ok Projection.empty) (commits t)

(* Registration validates the lens against the version it evolves from,
   computes Default_views.column_plan, materializes the default view table
   from the log at the new schema version, and swaps it under the schema's
   stable name via Rebuild. *)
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
      | Ok () -> (
          match Default_views.column_plan schema with
          | Error error ->
              Error (Bad_schema (Default_views.string_of_error error))
          | Ok columns -> (
              let hash, values =
                Values.add t.values Values.Schema
                  (Bytes.of_string (Csexp.encode (Schema.to_csexp schema)))
              in
              let t_with_schema =
                { t with values; schemas = (hash, schema) :: t.schemas }
              in
              match build_default_view_table t_with_schema schema columns with
              | Error _ as err -> err
              | Ok table -> (
                  let spec =
                    {
                      schema_hash = hash;
                      version = schema.Schema.version;
                      columns;
                    }
                  in
                  match
                    Rebuild.begin_build t.default_views schema.Schema.name spec
                  with
                  | Error err ->
                      Error (Rebuild_error (Rebuild.string_of_error err))
                  | Ok building -> (
                      match Rebuild.swap building schema.Schema.name with
                      | Error err ->
                          Error (Rebuild_error (Rebuild.string_of_error err))
                      | Ok default_views ->
                          let default_view_tables =
                            StringMap.add hash table t.default_view_tables
                          in
                          Ok
                            ( hash,
                              {
                                t_with_schema with
                                default_views;
                                default_view_tables;
                              } ))))))

(* One write: validate the document, store its value, chain the commit,
   append it, and update the live default view for that schema. A stale
   [prev] is refused with the current head, untouched. *)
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
          let schema_opt = Some schema_hash in
          let head_opt = Some head in
          let prev_chain = last_chain t in
          let chain =
            Log_commits.chain_hash ~prev_chain ~entity ~prev ~head:head_opt
              ~schema:schema_opt ~author ~actor ~reason ~tx ~at
          in
          let record =
            {
              Log_ordering.entity;
              prev;
              head = head_opt;
              schema = schema_opt;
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
          | Ok (seq, ordering) -> (
              let commit = commit_of_write seq record in
              let t_written = { t with ordering; values } in
              match Rebuild.live t.default_views schema.Schema.name with
              | None -> Ok (commit, t_written)
              | Some spec -> (
                  match schema_of_hash t_written spec.schema_hash with
                  | None -> Error (Unknown_schema spec.schema_hash)
                  | Some live_schema -> (
                      let current_table =
                        Option.value
                          (StringMap.find_opt spec.schema_hash
                             t.default_view_tables)
                          ~default:Projection.empty
                      in
                      match
                        apply_default_view_commit t_written live_schema
                          spec.columns current_table commit
                      with
                      | Error _ as err -> err
                      | Ok updated_table ->
                          let default_view_tables =
                            StringMap.add spec.schema_hash updated_table
                              t.default_view_tables
                          in
                          Ok
                            (commit, { t_written with default_view_tables }))))))

(* The head commit of an entity, or None for an unknown entity. *)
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

(* Heads are a derived index: rebuild them by folding the commits by seq,
   propagating any Log_refs error. *)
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
  | Ok refs -> Ok refs
  | Error error -> Error (Refs_error (Log_refs.string_of_error error))

let compare_order cmp order =
  match cmp with
  | Declarative.Eq -> order = 0
  | Declarative.Ne -> order <> 0
  | Declarative.Lt -> order < 0
  | Declarative.Le -> order <= 0
  | Declarative.Gt -> order > 0
  | Declarative.Ge -> order >= 0

(* Refuse any declarative predicate that reads a :personal field. *)
let rec check_predicate_personal (schema : Schema.schema) = function
  | Declarative.Compare (field, _, _) -> (
      match Personal.projectable schema field with
      | Ok () -> Ok ()
      | Error (Personal.Personal_field name) -> Error (Personal_field name))
  | Declarative.Not inner -> check_predicate_personal schema inner
  | Declarative.And predicates | Declarative.Or predicates ->
      List.fold_left
        (fun acc predicate ->
          match acc with
          | Error _ as err -> err
          | Ok () -> check_predicate_personal schema predicate)
        (Ok ()) predicates

let check_where_personal schema = function
  | None -> Ok ()
  | Some predicate -> check_predicate_personal schema predicate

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

(* Project one live card entity at its latest version (for head-based
   verification comparisons). *)
let card_row t entity =
  match head_commit t entity with
  | None -> Ok None
  | Some commit -> (
      let version = latest_version t "card" in
      match
        decode_commit_as t ~schema_name:"card" ~version
          ~head:commit.Log_commits.head ~schema:commit.Log_commits.schema
      with
      | Error _ as err -> err
      | Ok `Tombstone | Ok `Other_schema | Ok `Newer_version -> Ok None
      | Ok (`Doc (schema, document)) -> (
          match project_row schema ~entity document with
          | Error _ as err -> err
          | Ok row -> Ok (Some row)))

(* The cards projection at a specific schema version: replays every commit
   in seq order by decoding that commit's own head/schema through the lens
   chain, projecting non-personal fields via Personal.projectable, and
   filtering by the declarative where clause. *)
let cards_at_version ?where ~version t =
  match schema_by_version t "card" version with
  | None ->
      Error
        (Bad_schema
           (Printf.sprintf "schema %S version %d is not registered" "card"
              version))
  | Some (_, target_schema) -> (
      match check_where_personal target_schema where with
      | Error _ as err -> err
      | Ok () ->
          List.fold_left
            (fun acc (_, (write : Log_ordering.write)) ->
              match acc with
              | Error _ as err -> err
              | Ok table -> (
                  let entity = write.Log_ordering.entity in
                  match
                    decode_commit_as t ~schema_name:"card" ~version
                      ~head:write.Log_ordering.head
                      ~schema:write.Log_ordering.schema
                  with
                  | Error _ as err -> err
                  | Ok `Other_schema | Ok `Newer_version -> Ok table
                  | Ok `Tombstone -> delete table entity
                  | Ok (`Doc (schema, document)) -> (
                      match project_row schema ~entity document with
                      | Error _ as err -> err
                      | Ok row ->
                          if keep where row then upsert table entity row
                          else delete table entity)))
            (Ok Projection.empty) (commits t))

let cards ?where t = cards_at_version ?where ~version:(latest_version t "card") t

let enter_lane_ops table lane =
  match Projection.get table lane with
  | None ->
      [
        Projection.Upsert
          (lane, [ ("lane", Projection.Text lane); ("count", Projection.Int 1) ]);
      ]
  | Some _ -> [ Projection.Add { key = lane; column = "count"; delta = 1 } ]

let retract_lane_ops table lane =
  match Projection.get table lane with
  | Some row -> (
      match List.assoc_opt "count" row with
      | Some (Projection.Int 1) ->
          [
            Projection.Subtract { key = lane; column = "count"; delta = 1 };
            Projection.Delete lane;
          ]
      | _ -> [ Projection.Subtract { key = lane; column = "count"; delta = 1 } ])
  | None ->
      (* Emit Subtract anyway so Projection.apply reports Missing_row instead
         of silently ignoring an inconsistent retraction. *)
      [ Projection.Subtract { key = lane; column = "count"; delta = 1 } ]

(* The retractable aggregate: a row per lane with a count, replayed from
   each commit's own document at [write.head]/[write.schema] and maintained
   explicitly with Projection.Add and Projection.Subtract. *)
let lane_counts_ops ?where t =
  let version = latest_version t "card" in
  match schema_by_version t "card" version with
  | None ->
      Error
        (Bad_schema
           (Printf.sprintf "schema %S version %d is not registered" "card"
              version))
  | Some (_, target_schema) -> (
      match check_where_personal target_schema where with
      | Error _ as err -> err
      | Ok () ->
          let step acc (seq, (write : Log_ordering.write)) =
            match acc with
            | Error _ as err -> err
            | Ok (lanes, table, trace) -> (
                let entity = write.Log_ordering.entity in
                let previous = StringMap.find_opt entity lanes in
                match
                  decode_commit_as t ~schema_name:"card" ~version
                    ~head:write.Log_ordering.head
                    ~schema:write.Log_ordering.schema
                with
                | Error _ as err -> err
                | Ok `Other_schema | Ok `Newer_version ->
                    Ok (lanes, table, (seq, []) :: trace)
                | Ok `Tombstone -> (
                    match previous with
                    | None -> Ok (lanes, table, (seq, []) :: trace)
                    | Some prev_lane -> (
                        let ops = retract_lane_ops table prev_lane in
                        match apply table ops with
                        | Error _ as err -> err
                        | Ok table ->
                            Ok
                              ( StringMap.remove entity lanes,
                                table,
                                (seq, ops) :: trace )))
                | Ok (`Doc (schema, document)) -> (
                    match project_row schema ~entity document with
                    | Error _ as err -> err
                    | Ok row ->
                        let lane = text_of (field_value document "lane") in
                        if not (keep where row) then
                          match previous with
                          | None -> Ok (lanes, table, (seq, []) :: trace)
                          | Some prev_lane -> (
                              let ops = retract_lane_ops table prev_lane in
                              match apply table ops with
                              | Error _ as err -> err
                              | Ok table ->
                                  Ok
                                    ( StringMap.remove entity lanes,
                                      table,
                                      (seq, ops) :: trace ))
                        else
                          match previous with
                          | Some same when String.equal same lane ->
                              Ok (lanes, table, (seq, []) :: trace)
                          | Some prev_lane -> (
                              let ops =
                                retract_lane_ops table prev_lane
                                @ enter_lane_ops table lane
                              in
                              match apply table ops with
                              | Error _ as err -> err
                              | Ok table ->
                                  Ok
                                    ( StringMap.add entity lane lanes,
                                      table,
                                      (seq, ops) :: trace ))
                          | None -> (
                              let ops = enter_lane_ops table lane in
                              match apply table ops with
                              | Error _ as err -> err
                              | Ok table ->
                                  Ok
                                    ( StringMap.add entity lane lanes,
                                      table,
                                      (seq, ops) :: trace ))))
          in
          match
            List.fold_left step
              (Ok (StringMap.empty, Projection.empty, []))
              (commits t)
          with
          | Error _ as err -> err
          | Ok (_, table, trace) -> Ok (table, List.rev trace))

let lane_counts ?where t =
  match lane_counts_ops ?where t with
  | Error _ as err -> err
  | Ok (table, _) -> Ok table

let merge_rows left right =
  List.fold_left
    (fun acc (name, value) ->
      if List.mem_assoc name acc then acc else acc @ [ (name, value) ])
    left right

(* A join view over two projections, joined on their shared row key.
   [join_live] resolves both sides through the shared [Rebuild.t] registry,
   so a rebuild-and-swap of either side is visible without recreating the
   view. *)
let join left right =
  let right_rows = Projection.fold right in
  List.filter_map
    (fun (key, left_row) ->
      match List.assoc_opt key right_rows with
      | None -> None
      | Some right_row -> Some (key, merge_rows left_row right_row))
    (Projection.fold left)

let join_live (registry : Projection.t Rebuild.t) ~left ~right =
  match (Rebuild.live registry left, Rebuild.live registry right) with
  | Some left_table, Some right_table -> Ok (join left_table right_table)
  | None, _ -> Error (Rebuild_error (Printf.sprintf "no live projection %S" left))
  | _, None ->
      Error (Rebuild_error (Printf.sprintf "no live projection %S" right))

(* Look up the default-view column plan for a registered schema hash. *)
let default_view t hash =
  match schema_of_hash t hash with
  | None -> Error (Unknown_schema hash)
  | Some schema -> (
      match Default_views.column_plan schema with
      | Ok columns -> Ok columns
      | Error error -> Error (Bad_schema (Default_views.string_of_error error)))

let snapshot_of_spec t (spec : default_view_spec) =
  let table =
    Option.value
      (StringMap.find_opt spec.schema_hash t.default_view_tables)
      ~default:Projection.empty
  in
  {
    schema_hash = spec.schema_hash;
    version = spec.version;
    columns = spec.columns;
    table;
  }

let live_default_view t name =
  Option.map (snapshot_of_spec t) (Rebuild.live t.default_views name)

let previous_default_view t name =
  Option.map (snapshot_of_spec t) (Rebuild.previous t.default_views name)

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
            ( table,
              Health.fail health ~seq ~entity:write.Log_ordering.entity
                ~error:detail ))
  in
  go Projection.empty (Health.healthy 0) (commits t)

(* A projection program that decodes each commit at its own head/schema
   through the lens chain (never reading the entity's final head) and
   applies its row operation. *)
let card_program ?version t (commit : commit) table =
  let target_version =
    match version with Some v -> v | None -> latest_version t "card"
  in
  match
    decode_commit_as t ~schema_name:"card" ~version:target_version
      ~head:commit.Log_commits.head ~schema:commit.Log_commits.schema
  with
  | Error error -> Error (string_of_error error)
  | Ok `Other_schema | Ok `Newer_version -> Ok table
  | Ok `Tombstone -> (
      match delete table commit.Log_commits.entity with
      | Ok table -> Ok table
      | Error error -> Error (string_of_error error))
  | Ok (`Doc (schema, document)) -> (
      match project_row schema ~entity:commit.Log_commits.entity document with
      | Error error -> Error (string_of_error error)
      | Ok row -> (
          match upsert table commit.Log_commits.entity row with
          | Ok table -> Ok table
          | Error error -> Error (string_of_error error)))
