(* Midden_store.Store: the durable Postgres store over Midden.

   commits plus values are the write truth. heads, schema_refs,
   schema_versions, default views, and declarative projections are
   derived indexes. Every log write serializes on one transaction-scoped
   advisory lock, so the global sequence is allocated in commit-visibility
   order and each namespace has a single verifiable chain prefix hash.
   Content-addressed blobs (put_blob/get_blob/blob_len/has_blob) bypass
   the advisory lock and use kind-blind sha256(exact_bytes) deduplication. *)

open Midden

module V = Pgx.Value

type t = Db.pool

type head = Log_refs.head = {
  entity : string;
  head : string option;
  schema : string option;
  seq : int;
}

type error =
  | Conflict of { entity : string; head : string option }
  | Unknown_schema of string
  | Unknown_schema_version of { name : string; version : int }
  | Invalid_document of Schema.error
  | Bad_entity of string
  | Bad_attribution of string
  | Bad_schema_name of string
  | Duplicate_write of string
  | Schema_change of { entity : string; current : string; requested : string }
  | Schema_conflict of { name : string; registered : string; requested : string }
  | Invalid_lens of Schema.error
  | Unsupported_default_view of string
  | Bad_projection of string
  | Unknown_projection of string
  | Bad_subscription of string
  | Unknown_cursor of string
  | Stale_ack of { name : string; have : int; got : int }
  | Corrupt of string
  | Postgres of string

let string_of_error = function
  | Conflict { entity; head } ->
      Printf.sprintf "conflict on %s: current head is %s" entity
        (match head with None -> "none" | Some hash -> hash)
  | Unknown_schema hash -> Printf.sprintf "schema %S is not registered" hash
  | Unknown_schema_version { name; version } ->
      Printf.sprintf "schema %S has no stored version %d" name version
  | Invalid_document error -> Schema.string_of_error error
  | Bad_entity entity -> Printf.sprintf "%S is not a valid entity UUID" entity
  | Bad_attribution detail -> Printf.sprintf "bad attribution: %s" detail
  | Bad_schema_name detail -> Printf.sprintf "bad schema name: %s" detail
  | Duplicate_write entity ->
      Printf.sprintf "entity %s appears more than once in one transaction" entity
  | Schema_change { entity; current; requested } ->
      Printf.sprintf "entity %s cannot move from schema %s to %s" entity current
        requested
  | Schema_conflict { name; registered; requested } ->
      Printf.sprintf
        "schema %S is already registered as %s; %s is not a newer version"
        name registered requested
  | Invalid_lens error ->
      Printf.sprintf "invalid lens: %s" (Schema.string_of_error error)
  | Unsupported_default_view reason ->
      Printf.sprintf "cannot create the default view: %s" reason
  | Bad_projection detail -> Printf.sprintf "bad projection: %s" detail
  | Unknown_projection name -> Printf.sprintf "projection %S is not defined" name
  | Bad_subscription detail -> Printf.sprintf "bad subscription: %s" detail
  | Unknown_cursor name -> Printf.sprintf "cursor %S is not registered" name
  | Stale_ack { name; have; got } ->
      Printf.sprintf "stale ack for %S: cursor is at %d, got %d" name have got
  | Corrupt detail -> Printf.sprintf "stored data is corrupt: %s" detail
  | Postgres detail -> Printf.sprintf "postgres: %s" detail

exception Domain_error of error

let fail error = raise (Domain_error error)

let run f =
  try Ok (f ()) with
  | Domain_error error -> Error error
  | Pgx.PostgreSQL_Error (message, _) -> Error (Postgres message)
  | Db.Error message -> Error (Postgres message)

let connect ?size cfg =
  let pool = Db.init ?size cfg in
  Db.bootstrap pool;
  pool

let config_from_env = Db.config_from_env

let connect_env ?size () = connect ?size (config_from_env ())

let pool t = t

let ping = Db.ping

let local_ns = "local"

let advisory_lock connection =
  ignore
    (Db.q_conn ~params:[ V.of_int32 0x4D494454l ] connection
       "SELECT pg_advisory_xact_lock($1::bigint)")

let sha256 text = Digestif.SHA256.(to_hex (digest_string text))

let quote_identifier name =
  "\"" ^ String.concat "\"\"" (String.split_on_char '"' name) ^ "\""

let canonical_entity entity =
  match Uuidm.of_string entity with
  | Some uuid -> Uuidm.to_string uuid
  | None -> fail (Bad_entity entity)

let normalize_optional = function Some "" -> None | value -> value

let internal_prefix = "midden_internal_"

let check_schema_name (schema : Schema.schema) =
  if String.starts_with ~prefix:internal_prefix schema.Schema.name then
    fail
      (Bad_schema_name
         (Printf.sprintf "schema name %S uses the reserved %s prefix"
            schema.Schema.name internal_prefix))
  else if String.length schema.Schema.name > 63 then
    fail
      (Bad_schema_name
         (Printf.sprintf
            "schema name %S is longer than PostgreSQL's 63-byte identifier \
             limit"
            schema.Schema.name))

let internal_name kind (schema : Schema.schema) =
  internal_prefix ^ kind ^ "_" ^ String.sub (sha256 schema.name) 0 32

let notify_commit connection seq =
  ignore
    (Db.q_conn
       ~params:[ V.of_string (string_of_int seq) ]
       connection
       "SELECT pg_notify('midden_commits', $1)")

(* -- lock-free kind-blind blob CAS ----------------------------------- *)

let put_blob pool bytes =
  run (fun () ->
      let hash = sha256 bytes in
      Db.q_unit
        ~params:[ V.of_string hash; V.of_binary bytes; V.of_string "blob" ]
        pool
        "INSERT INTO midden_values (hash, bytes, kind) VALUES ($1, $2, $3) \
         ON CONFLICT (hash) DO NOTHING";
      hash)

let get_blob pool hash =
  run (fun () ->
      match
        Db.q ~params:[ V.of_string hash ] pool
          "SELECT bytes FROM midden_values WHERE hash = $1"
      with
      | [] -> None
      | [ row ] -> Some (V.to_binary_exn (List.nth row 0))
      | _ -> fail (Corrupt ("multiple values for " ^ hash)))

let blob_len pool hash =
  run (fun () ->
      match
        Db.q ~params:[ V.of_string hash ] pool
          "SELECT octet_length(bytes)::bigint FROM midden_values WHERE hash = $1"
      with
      | [] -> None
      | [ row ] -> Some (Int64.to_int (V.to_int64_exn (List.nth row 0)))
      | _ -> fail (Corrupt ("multiple values for " ^ hash)))

let has_blob pool hash =
  run (fun () ->
      match
        Db.q ~params:[ V.of_string hash ] pool
          "SELECT 1 FROM midden_values WHERE hash = $1"
      with
      | [] -> false
      | _ -> true)

(* -- row decoding ---------------------------------------------------- *)

let column row i = List.nth row i
let required_text row i = V.to_string_exn (column row i)
let optional_text row i = V.to_string (column row i)
let required_int row i = Int64.to_int (V.to_int64_exn (column row i))
let optional_binary row i = V.to_binary (column row i)

let at_expression alias =
  Printf.sprintf
    "to_char(%s.at AT TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS\"Z\"')" alias

let commit_columns =
  "c.seq, c.entity::text, c.prev, c.head, c.schema, c.author, c.actor, \
   c.reason, c.tx::text, " ^ at_expression "c" ^ ", c.chain"

let commit_of_row row =
  {
    Log_commits.seq = required_int row 0;
    entity = required_text row 1;
    prev = optional_text row 2;
    head = optional_text row 3;
    schema = optional_text row 4;
    author = required_text row 5;
    actor = optional_text row 6;
    reason = optional_text row 7;
    tx = required_text row 8;
    at = required_text row 9;
    chain = required_text row 10;
  }

let decode_csexp bytes =
  match Csexp.decode bytes with
  | Ok value -> value
  | Error error -> fail (Corrupt (Csexp.string_of_error error))

let schema_of_bytes bytes =
  let value = decode_csexp bytes in
  match Schema.of_csexp value with
  | Ok schema -> schema
  | Error error -> fail (Corrupt (Schema.string_of_error error))

(* -- schemas and lenses ---------------------------------------------- *)

type schemas = {
  by_hash : (string, Schema.schema) Hashtbl.t;
  by_version : (string * int, string * Schema.schema) Hashtbl.t;
}

let load_schemas connection =
  let by_hash = Hashtbl.create 16 in
  let by_version = Hashtbl.create 16 in
  let add_row row =
    let hash = required_text row 0 in
    if not (Hashtbl.mem by_hash hash) then begin
      let schema = schema_of_bytes (V.to_binary_exn (column row 1)) in
      Hashtbl.replace by_hash hash schema;
      let key = (schema.Schema.name, schema.Schema.version) in
      match Hashtbl.find_opt by_version key with
      | Some (other, _) when not (String.equal other hash) ->
          fail
            (Corrupt
               (Printf.sprintf "schema %s v%d has two stored hashes"
                  schema.Schema.name schema.Schema.version))
      | _ -> Hashtbl.replace by_version key (hash, schema)
    end
  in
  Db.q_conn connection
    "SELECT sv.hash, v.bytes FROM midden_schema_versions sv \
     JOIN midden_values v ON v.hash = sv.hash"
  |> List.iter add_row;
  Db.q_conn connection
    "SELECT hash, bytes FROM midden_values WHERE kind = 'schema'"
  |> List.iter add_row;
  { by_hash; by_version }

let schema_by_hash schemas hash =
  match Hashtbl.find_opt schemas.by_hash hash with
  | Some schema -> schema
  | None -> fail (Unknown_schema hash)

let schema_by_version schemas ~name ~version =
  match Hashtbl.find_opt schemas.by_version (name, version) with
  | Some entry -> entry
  | None -> fail (Unknown_schema_version { name; version })

let schema_of_hash_conn connection hash =
  match
    Db.q_conn ~params:[ V.of_string hash ] connection
      "SELECT v.bytes FROM midden_schema_versions sv \
       JOIN midden_values v ON v.hash = sv.hash \
       WHERE sv.hash = $1 LIMIT 1"
  with
  | [ row ] -> schema_of_bytes (V.to_binary_exn (column row 0))
  | _ -> (
      match
        Db.q_conn ~params:[ V.of_string hash ] connection
          "SELECT bytes FROM midden_values WHERE hash = $1 AND kind = 'schema'"
      with
      | [] -> fail (Unknown_schema hash)
      | [ row ] -> schema_of_bytes (V.to_binary_exn (column row 0))
      | _ -> fail (Corrupt ("multiple schema values for " ^ hash)))

let schema_ref_conn connection name =
  match
    Db.q_conn ~params:[ V.of_string name ] connection
      "SELECT hash, version FROM midden_schema_refs WHERE name = $1"
  with
  | [] -> None
  | [ row ] -> Some (required_text row 0, required_int row 1)
  | _ -> fail (Corrupt ("multiple schema refs for " ^ name))

let registered_schema connection name =
  match schema_ref_conn connection name with
  | None -> fail (Unknown_schema name)
  | Some (hash, _) -> (hash, schema_of_hash_conn connection hash)

let lens_document schemas ~(source : Schema.schema) ~(target : Schema.schema)
    document =
  let source_hash = Borge_binding.schema_hash source in
  let target_hash = Borge_binding.schema_hash target in
  if String.equal source_hash target_hash then
    Schema.validate_document target document
  else if source.Schema.version > target.Schema.version then
    Error
      (Schema.Lens_source
         (Printf.sprintf "cannot lens %s backwards from v%d to v%d"
            target.Schema.name source.Schema.version target.Schema.version))
  else if source.Schema.version = target.Schema.version then
    Error
      (Schema.Lens_source
         (Printf.sprintf "%s v%d has two different stored hashes"
            target.Schema.name target.Schema.version))
  else
    let rec chain (current : Schema.schema) acc =
      if current.Schema.version = source.Schema.version then
        if String.equal (Borge_binding.schema_hash current) source_hash then
          Ok acc
        else
          Error
            (Schema.Lens_source
               (Printf.sprintf "%s v%d does not match the stored source"
                  current.Schema.name current.Schema.version))
      else
        match current.Schema.lens with
        | Some (previous, _) when previous < current.Schema.version ->
            let _, previous_schema =
              schema_by_version schemas ~name:source.Schema.name ~version:previous
            in
            chain previous_schema (current :: acc)
        | Some (previous, _) ->
            Error
              (Schema.Lens_source
                 (Printf.sprintf "%s v%d has a non-decreasing from version %d"
                    current.Schema.name current.Schema.version previous))
        | None ->
            Error
              (Schema.Lens_source
                 (Printf.sprintf "%s v%d has no from clause" current.Schema.name
                    current.Schema.version))
    in
    match chain target [] with
    | Error _ as error -> error
    | Ok steps ->
        let rec apply (current : Schema.schema) doc = function
          | [] -> Schema.validate_document target doc
          | next :: rest -> (
              match Schema.apply_lens current next doc with
              | Error _ as error -> error
              | Ok doc -> apply next doc rest)
        in
        apply source document steps

(* -- default views --------------------------------------------------- *)

let array_base = function
  | Default_views.Text -> "text"
  | Default_views.Bigint -> "bigint"
  | Default_views.Boolean -> "boolean"
  | Default_views.Timestamptz -> "timestamptz"
  | Default_views.Bytea -> "bytea"
  | Default_views.Uuid -> "uuid"
  | Default_views.Jsonb | Default_views.Array _ -> "jsonb"

let column_definition (column : Default_views.column) =
  let base =
    match column.typ with
    | Default_views.Array element -> array_base element ^ "[]"
    | typ -> Default_views.string_of_sql_type typ
  in
  Printf.sprintf "%s %s%s" (quote_identifier column.name) base
    (if column.nullable then "" else " NOT NULL")

let column_plan (schema : Schema.schema) =
  match Default_views.column_plan schema with
  | Ok columns -> columns
  | Error (Default_views.Clash name) ->
      fail
        (Unsupported_default_view
           (Printf.sprintf "field %S shadows a metadata column" name))

let projected_columns (schema : Schema.schema) =
  List.filter
    (fun (column : Default_views.column) ->
      not (List.mem column.name [ "entity"; "seq"; "author"; "at" ]))
    (column_plan schema)

let check_projectable columns =
  match
    List.find_opt
      (fun (column : Default_views.column) -> column.typ = Default_views.Jsonb)
      columns
  with
  | Some column ->
      fail
        (Unsupported_default_view
           (Printf.sprintf
              "field %S maps to jsonb, whose document representation is not \
               defined yet"
              column.name))
  | None -> ()

let constraint_name (schema : Schema.schema) hash =
  Printf.sprintf "midden_%s" (String.sub (sha256 (schema.name ^ ":" ^ hash)) 0 16)

let create_default_table connection ~table ~(schema : Schema.schema) ~hash =
  let columns = projected_columns schema in
  check_projectable columns;
  let definitions = List.map column_definition columns in
  let sql =
    Printf.sprintf
      "CREATE TABLE %s (%s, entity uuid NOT NULL, seq bigint NOT NULL, \
       author text NOT NULL, at timestamptz NOT NULL, CONSTRAINT %s PRIMARY \
       KEY (entity))"
      (quote_identifier table)
      (String.concat ", " definitions)
      (quote_identifier (constraint_name schema hash))
  in
  Db.q_conn_unit connection sql

let create_default_view connection (schema : Schema.schema) hash =
  create_default_table connection ~table:schema.name ~schema ~hash;
  hash

(* The default view is a derived index, so registration may have to repair
   it: a table dropped between two identical registrations is recreated and
   replayed from the live heads rather than silently left missing. *)
let default_view_exists connection name =
  match
    Db.q_conn ~params:[ V.of_string name ] connection
      "SELECT 1 FROM pg_tables WHERE schemaname = current_schema() AND \
       tablename = $1"
  with
  | [] -> false
  | _ -> true

let param_of_atom atom_type value =
  match (atom_type, value) with
  | (Schema.String | Schema.Time), Csexp.Atom atom -> V.of_string atom
  | Schema.Int, Csexp.Atom atom -> V.of_int64 (Int64.of_string atom)
  | Schema.Bool, Csexp.Atom atom -> V.of_bool (String.equal atom "true")
  | Schema.Bytes, Csexp.Atom atom -> V.of_binary atom
  | Schema.Any, _ ->
      fail
        (Unsupported_default_view
           ":any maps to jsonb, whose document representation is not defined yet")
  | _ -> fail (Unsupported_default_view "a validated list element changed shape")

let param_of_type typ value =
  match (typ, value) with
  | Schema.Atom atom_type, value -> param_of_atom atom_type value
  | Schema.Ref _, Csexp.Atom target -> V.of_string target
  | Schema.List atom_type, Csexp.List values ->
      V.of_list (List.map (param_of_atom atom_type) values)
  | _ ->
      fail (Unsupported_default_view "a validated document value changed shape")

let cast_of_sql_type = function
  | Default_views.Array element -> array_base element ^ "[]"
  | typ -> Default_views.string_of_sql_type typ

let entries_of_document document =
  match document with
  | Csexp.List entries ->
      List.map
        (function
          | Csexp.List [ Csexp.Atom key; value ] -> (key, value)
          | _ -> fail (Corrupt "a validated document is not a record"))
        entries
  | Csexp.Atom _ -> fail (Corrupt "a validated document is an atom")

let project_row_into connection ~table ~(schema : Schema.schema) ?head ~entity
    ~seq ~author ~at document =
  let table = quote_identifier table in
  match head with
  | None ->
      Db.q_conn_unit
        ~params:[ V.of_string entity ]
        connection
        (Printf.sprintf "DELETE FROM %s WHERE entity = $1::uuid" table)
  | Some _ ->
      let entries = entries_of_document document in
      let columns = column_plan schema in
      let field name =
        match
          List.find_opt
            (fun (field : Schema.field) -> field.name = name)
            schema.fields
        with
        | Some field -> field
        | None -> fail (Corrupt (Printf.sprintf "registered schema lacks %S" name))
      in
      let value_of (column : Default_views.column) =
        match column.name with
        | "entity" -> V.of_string entity
        | "seq" -> V.of_int64 (Int64.of_int seq)
        | "author" -> V.of_string author
        | "at" -> V.of_string at
        | name -> (
            match List.assoc_opt name entries with
            | Some value -> param_of_type (field name).typ value
            | None ->
                if column.nullable then V.null
                else
                  fail
                    (Corrupt (Printf.sprintf "validated document lacks %S" name)))
      in
      let names =
        List.map (fun (column : Default_views.column) -> column.name) columns
      in
      let values = List.map value_of columns in
      let casts =
        List.map
          (fun (column : Default_views.column) -> cast_of_sql_type column.typ)
          columns
      in
      let placeholders =
        List.mapi
          (fun index cast -> Printf.sprintf "$%d::%s" (index + 1) cast)
          casts
      in
      let updates =
        List.map
          (fun name ->
            Printf.sprintf "%s = EXCLUDED.%s" (quote_identifier name)
              (quote_identifier name))
          names
      in
      let sql =
        Printf.sprintf
          "INSERT INTO %s (%s) VALUES (%s) ON CONFLICT (entity) DO UPDATE SET %s"
          table
          (String.concat ", " (List.map quote_identifier names))
          (String.concat ", " placeholders)
          (String.concat ", " updates)
      in
      Db.q_conn_unit ~params:values connection sql

let schema_hashes_for schemas name =
  Hashtbl.fold
    (fun (schema_name, _version) (hash, _schema) acc ->
      if String.equal schema_name name then hash :: acc else acc)
    schemas.by_version []

let replay_into connection ~table ~(schema : Schema.schema) schemas =
  let hashes = schema_hashes_for schemas schema.name in
  let params =
    [ V.of_string local_ns; V.of_list (List.map V.of_string hashes) ]
  in
  Db.q_conn ~params connection
    ("SELECT h.entity::text, h.schema, c.seq, c.author, " ^ at_expression "c"
   ^ ", v.bytes, c.head FROM midden_heads h JOIN midden_commits c ON c.seq = \
      h.seq JOIN midden_values v ON v.hash = c.head WHERE h.namespace = $1 \
      AND h.head IS NOT NULL AND h.schema = ANY($2::text[]) ORDER BY c.seq")
  |> List.iter (fun row ->
         let stored = schema_by_hash schemas (required_text row 1) in
         let document = decode_csexp (V.to_binary_exn (column row 5)) in
         let document =
           match lens_document schemas ~source:stored ~target:schema document with
           | Ok document -> document
           | Error error -> fail (Invalid_lens error)
         in
         project_row_into connection ~table ~schema
           ~head:(Some (required_text row 6))
           ~entity:(required_text row 0) ~seq:(required_int row 2)
           ~author:(required_text row 3) ~at:(required_text row 4) document)

let swap_default_view connection ~(schema : Schema.schema) ~hash schemas =
  let build = internal_name "build" schema in
  let previous = internal_name "previous" schema in
  Db.q_conn_unit connection
    (Printf.sprintf "DROP TABLE IF EXISTS %s" (quote_identifier previous));
  create_default_table connection ~table:build ~schema ~hash;
  replay_into connection ~table:build ~schema schemas;
  Db.q_conn_unit connection
    (Printf.sprintf "ALTER TABLE %s RENAME TO %s"
       (quote_identifier schema.name) (quote_identifier previous));
  Db.q_conn_unit connection
    (Printf.sprintf "ALTER TABLE %s RENAME TO %s"
       (quote_identifier build) (quote_identifier schema.name))

(* -- durable declarative projections --------------------------------- *)

type projection_info = {
  name : string;
  form_hash : string;
  schema_name : string;
  schema_version : int;
  cursor_seq : int;
}

let is_aggregate_projection (proj : Declarative.t) =
  proj.group <> [] || proj.aggregates <> []

let is_optional_field (field : Schema.field) =
  List.mem Schema.Optional field.modifiers

let find_schema_field (schema : Schema.schema) name =
  List.find_opt (fun (f : Schema.field) -> String.equal f.name name) schema.fields

let sql_type_of_source (schema : Schema.schema) source =
  match source with
  | "entity" -> (Default_views.Uuid, false)
  | "seq" -> (Default_views.Bigint, false)
  | "author" -> (Default_views.Text, false)
  | "at" -> (Default_views.Timestamptz, false)
  | name -> (
      match find_schema_field schema name with
      | None ->
          fail
            (Bad_projection
               (Printf.sprintf "field %S does not exist in schema %s v%d" name
                  schema.name schema.version))
      | Some _ ->
          (match Personal.projectable schema name with
          | Error (Personal.Personal_field personal) ->
              fail
                (Bad_projection
                   (Printf.sprintf "field %S is :personal and cannot be projected"
                      personal))
          | Ok () -> ());
          let plan = column_plan schema in
          match
            List.find_opt (fun (c : Default_views.column) -> c.name = name) plan
          with
          | Some col ->
              if col.typ = Default_views.Jsonb then
                fail
                  (Bad_projection
                     (Printf.sprintf "field %S has unsupported jsonb type" name));
              (col.typ, col.nullable)
          | None ->
              fail
                (Bad_projection
                   (Printf.sprintf "field %S is not projectable" name)))

let rec check_predicate_fields (schema : Schema.schema) = function
  | Declarative.Compare (field, _, _) ->
      ignore (sql_type_of_source schema field)
  | Declarative.Not p -> check_predicate_fields schema p
  | Declarative.And ps | Declarative.Or ps ->
      List.iter (check_predicate_fields schema) ps

let validate_projection_name connection name =
  if String.equal name "" then
    fail (Bad_projection "projection name is empty")
  else if String.starts_with ~prefix:"midden_" name then
    fail
      (Bad_projection
         (Printf.sprintf "projection name %S uses the reserved midden_ prefix"
            name))
  else if String.length name > 63 then
    fail
      (Bad_projection
         (Printf.sprintf "projection name %S exceeds PostgreSQL's 63-byte limit"
            name))
  else
    match schema_ref_conn connection name with
    | Some _ ->
        fail
          (Bad_projection
             (Printf.sprintf
                "projection name %S collides with a registered schema" name))
    | None -> ()

type proj_col = {
  output : string;
  source : string;
  typ : Default_views.sql_type;
  nullable : bool;
}

let row_projection_columns (proj : Declarative.t) (schema : Schema.schema) =
  let cols =
    if proj.columns = [] then
      List.map
        (fun (c : Default_views.column) ->
          { output = c.name; source = c.name; typ = c.typ; nullable = c.nullable })
        (column_plan schema)
    else
      let explicit =
        List.map
          (function
            | Declarative.Field f ->
                let typ, nullable = sql_type_of_source schema f in
                { output = f; source = f; typ; nullable }
            | Declarative.Renamed { output; source } ->
                let typ, nullable = sql_type_of_source schema source in
                { output; source; typ; nullable })
          proj.columns
      in
      let has_entity =
        List.exists (fun c -> String.equal c.output "entity") explicit
      in
      if has_entity then explicit
      else
        {
          output = "entity";
          source = "entity";
          typ = Default_views.Uuid;
          nullable = false;
        }
        :: explicit
  in
  cols

let aggregate_col_name = function
  | Declarative.Count -> "count"
  | Declarative.Sum field -> "sum_" ^ field

let has_count_agg (proj : Declarative.t) =
  List.exists (function Declarative.Count -> true | _ -> false) proj.aggregates

let count_column_name (proj : Declarative.t) =
  if has_count_agg proj then "count" else "_midden_count"

let validate_projection_spec connection schemas (proj : Declarative.t) =
  validate_projection_name connection proj.name;
  let _, target =
    schema_by_version schemas ~name:proj.schema ~version:proj.version
  in
  Option.iter (check_predicate_fields target) proj.where;
  if is_aggregate_projection proj then begin
    if proj.columns <> [] then
      fail
        (Bad_projection
           "columns clause cannot be combined with group/aggregate");
    List.iter
      (fun g ->
        match find_schema_field target g with
        | None ->
            fail
              (Bad_projection
                 (Printf.sprintf "group field %S does not exist in %s v%d" g
                    target.name target.version))
        | Some f ->
            (match Personal.projectable target g with
            | Error (Personal.Personal_field personal) ->
                fail
                  (Bad_projection
                     (Printf.sprintf "group field %S is :personal" personal))
            | Ok () -> ());
            if is_optional_field f then
              fail
                (Bad_projection
                   (Printf.sprintf "group field %S is :optional" g));
            ignore (sql_type_of_source target g))
      proj.group;
    List.iter
      (function
        | Declarative.Count -> ()
        | Declarative.Sum field -> (
            (match Personal.projectable target field with
            | Error (Personal.Personal_field personal) ->
                fail
                  (Bad_projection
                     (Printf.sprintf "sum field %S is :personal" personal))
            | Ok () -> ());
            match find_schema_field target field with
            | Some { typ = Schema.Atom Schema.Int; _ } -> ()
            | Some _ ->
                fail
                  (Bad_projection
                     (Printf.sprintf "sum field %S must be :int" field))
            | None ->
                fail
                  (Bad_projection
                     (Printf.sprintf "sum field %S does not exist in %s v%d"
                        field target.name target.version))))
      proj.aggregates;
    let valid_outputs =
      proj.group @ List.map aggregate_col_name proj.aggregates
    in
    List.iter
      (List.iter (fun col ->
           if not (List.mem col valid_outputs) then
             fail
               (Bad_projection
                  (Printf.sprintf "index column %S is not in projection output"
                     col))))
      proj.index;
    target
  end
  else begin
    let cols = row_projection_columns proj target in
    let valid_outputs = List.map (fun c -> c.output) cols in
    List.iter
      (List.iter (fun col ->
           if not (List.mem col valid_outputs) then
             fail
               (Bad_projection
                  (Printf.sprintf "index column %S is not in projection output"
                     col))))
      proj.index;
    target
  end

let create_projection_table connection (proj : Declarative.t)
    (target : Schema.schema) =
  let table_q = quote_identifier proj.name in
  Db.q_conn_unit connection (Printf.sprintf "DROP TABLE IF EXISTS %s" table_q);
  if is_aggregate_projection proj then begin
    let group_defs, pk_cols =
      if proj.group = [] then
        ([ "\"_midden_key\" integer NOT NULL" ], [ "_midden_key" ])
      else
        let defs =
          List.map
            (fun g ->
              let typ, _ = sql_type_of_source target g in
              column_definition
                { Default_views.name = g; typ; nullable = false })
            proj.group
        in
        (defs, proj.group)
    in
    let agg_defs =
      let seen = Hashtbl.create 4 in
      let defs =
        List.filter_map
          (fun agg ->
            let col = aggregate_col_name agg in
            if Hashtbl.mem seen col then None
            else (
              Hashtbl.add seen col ();
              Some (Printf.sprintf "%s bigint NOT NULL DEFAULT 0" (quote_identifier col))))
          proj.aggregates
      in
      if has_count_agg proj then defs
      else "\"_midden_count\" bigint NOT NULL DEFAULT 0" :: defs
    in
    let pk_name =
      Printf.sprintf "midden_proj_%s"
        (String.sub (sha256 (proj.name ^ ":" ^ Declarative.form_hash proj)) 0 16)
    in
    let sql =
      Printf.sprintf "CREATE TABLE %s (%s, CONSTRAINT %s PRIMARY KEY (%s))"
        table_q
        (String.concat ", " (group_defs @ agg_defs))
        (quote_identifier pk_name)
        (String.concat ", " (List.map quote_identifier pk_cols))
    in
    Db.q_conn_unit connection sql
  end
  else begin
    let cols = row_projection_columns proj target in
    let defs =
      List.map
        (fun c ->
          column_definition
            { Default_views.name = c.output; typ = c.typ; nullable = c.nullable })
        cols
    in
    let pk_name =
      Printf.sprintf "midden_proj_%s"
        (String.sub (sha256 (proj.name ^ ":" ^ Declarative.form_hash proj)) 0 16)
    in
    let sql =
      Printf.sprintf "CREATE TABLE %s (%s, CONSTRAINT %s PRIMARY KEY (entity))"
        table_q
        (String.concat ", " defs)
        (quote_identifier pk_name)
    in
    Db.q_conn_unit connection sql
  end;
  List.iteri
    (fun idx cols ->
      let idx_name =
        Printf.sprintf "midden_pidx_%s_%d"
          (String.sub (sha256 (proj.name ^ ":" ^ String.concat "," cols)) 0 16)
          idx
      in
      let sql =
        Printf.sprintf "CREATE INDEX IF NOT EXISTS %s ON %s (%s)"
          (quote_identifier idx_name) table_q
          (String.concat ", " (List.map quote_identifier cols))
      in
      Db.q_conn_unit connection sql)
    proj.index

let eval_cmp cmp order =
  match cmp with
  | Declarative.Eq -> order = 0
  | Declarative.Ne -> order <> 0
  | Declarative.Lt -> order < 0
  | Declarative.Le -> order <= 0
  | Declarative.Gt -> order > 0
  | Declarative.Ge -> order >= 0

let eval_predicate ~(entries : (string * Csexp.t) list) ~entity ~seq ~author ~at
    pred =
  let lookup field =
    match field with
    | "entity" -> Some (Csexp.Atom entity)
    | "seq" -> Some (Csexp.Atom (string_of_int seq))
    | "author" -> Some (Csexp.Atom author)
    | "at" -> Some (Csexp.Atom at)
    | _ -> List.assoc_opt field entries
  in
  let rec eval = function
    | Declarative.Compare (field, cmp, lit) -> (
        match (lookup field, lit) with
        | None, Declarative.Null -> cmp = Declarative.Eq
        | Some _, Declarative.Null -> cmp = Declarative.Ne
        | None, _ -> false
        | Some (Csexp.Atom s), Declarative.Str target ->
            eval_cmp cmp (String.compare s target)
        | Some (Csexp.Atom s), Declarative.Int target -> (
            match Int64.of_string_opt s with
            | Some n -> eval_cmp cmp (Int64.compare n (Int64.of_int target))
            | None -> false)
        | Some (Csexp.Atom s), Declarative.Bool target ->
            let b = String.equal s "true" in
            eval_cmp cmp (Bool.compare b target)
        | Some (Csexp.List _), _ -> false)
    | Declarative.Not p -> not (eval p)
    | Declarative.And ps -> List.for_all eval ps
    | Declarative.Or ps -> List.exists eval ps
  in
  eval pred

let matches_where (proj : Declarative.t) ~entries ~entity ~seq ~author ~at =
  match proj.where with
  | None -> true
  | Some pred -> eval_predicate ~entries ~entity ~seq ~author ~at pred

let value_of_source ~(target : Schema.schema) ~entries ~entity ~seq ~author ~at
    ~nullable source =
  match source with
  | "entity" -> V.of_string entity
  | "seq" -> V.of_int64 (Int64.of_int seq)
  | "author" -> V.of_string author
  | "at" -> V.of_string at
  | name -> (
      match List.assoc_opt name entries with
      | Some v -> (
          match find_schema_field target name with
          | Some f -> param_of_type f.typ v
          | None -> fail (Corrupt ("missing schema field " ^ name)))
      | None ->
          if nullable then V.null
          else fail (Corrupt ("validated document lacks " ^ name)))

let int_of_field entries field =
  match List.assoc_opt field entries with
  | Some (Csexp.Atom s) -> (
      match Int64.of_string_opt s with
      | Some n -> n
      | None -> 0L)
  | _ -> 0L

let apply_row_projection_delta connection (proj : Declarative.t)
    ~(target : Schema.schema) ~entity new_opt =
  let table_q = quote_identifier proj.name in
  match new_opt with
  | None ->
      Db.q_conn_unit
        ~params:[ V.of_string entity ]
        connection
        (Printf.sprintf "DELETE FROM %s WHERE entity = $1::uuid" table_q)
  | Some (doc, seq, author, at) ->
      let entries = entries_of_document doc in
      if not (matches_where proj ~entries ~entity ~seq ~author ~at) then
        Db.q_conn_unit
          ~params:[ V.of_string entity ]
          connection
          (Printf.sprintf "DELETE FROM %s WHERE entity = $1::uuid" table_q)
      else
        let cols = row_projection_columns proj target in
        let names = List.map (fun c -> c.output) cols in
        let values =
          List.map
            (fun c ->
              value_of_source ~target ~entries ~entity ~seq ~author ~at
                ~nullable:c.nullable c.source)
            cols
        in
        let placeholders =
          List.mapi
            (fun i c ->
              Printf.sprintf "$%d::%s" (i + 1) (cast_of_sql_type c.typ))
            cols
        in
        let updates =
          List.map
            (fun name ->
              Printf.sprintf "%s = EXCLUDED.%s" (quote_identifier name)
                (quote_identifier name))
            names
        in
        let sql =
          Printf.sprintf
            "INSERT INTO %s (%s) VALUES (%s) ON CONFLICT (entity) DO UPDATE SET %s"
            table_q
            (String.concat ", " (List.map quote_identifier names))
            (String.concat ", " placeholders)
            (String.concat ", " updates)
        in
        Db.q_conn_unit ~params:values connection sql

let apply_agg_projection_step connection (proj : Declarative.t)
    ~(target : Schema.schema) ~entity ~sign (doc, seq, author, at) =
  let entries = entries_of_document doc in
  if not (matches_where proj ~entries ~entity ~seq ~author ~at) then ()
  else
    let table_q = quote_identifier proj.name in
    let key_cols, key_vals, key_casts =
      if proj.group = [] then
        ([ "_midden_key" ], [ V.of_int 1 ], [ "integer" ])
      else
        let vals =
          List.map
            (fun g ->
              value_of_source ~target ~entries ~entity ~seq ~author ~at
                ~nullable:false g)
            proj.group
        in
        let casts =
          List.map
            (fun g ->
              let typ, _ = sql_type_of_source target g in
              cast_of_sql_type typ)
            proj.group
        in
        (proj.group, vals, casts)
    in
    let count_col = count_column_name proj in
    let sum_fields =
      let seen = Hashtbl.create 4 in
      List.filter_map
        (function
          | Declarative.Sum f ->
              let col = aggregate_col_name (Declarative.Sum f) in
              if Hashtbl.mem seen col then None
              else (
                Hashtbl.add seen col ();
                Some (col, int_of_field entries f))
          | Declarative.Count -> None)
        proj.aggregates
    in
    if sign > 0 then begin
      let all_cols =
        key_cols @ [ count_col ] @ List.map fst sum_fields
      in
      let all_vals =
        key_vals @ [ V.of_int64 1L ]
        @ List.map (fun (_, n) -> V.of_int64 n) sum_fields
      in
      let all_casts =
        key_casts @ [ "bigint" ] @ List.map (fun _ -> "bigint") sum_fields
      in
      let placeholders =
        List.mapi (fun i c -> Printf.sprintf "$%d::%s" (i + 1) c) all_casts
      in
      let updates =
        Printf.sprintf "%s = %s.%s + EXCLUDED.%s"
          (quote_identifier count_col) table_q (quote_identifier count_col)
          (quote_identifier count_col)
        :: List.map
             (fun (col, _) ->
               Printf.sprintf "%s = %s.%s + EXCLUDED.%s"
                 (quote_identifier col) table_q (quote_identifier col)
                 (quote_identifier col))
             sum_fields
      in
      let sql =
        Printf.sprintf
          "INSERT INTO %s (%s) VALUES (%s) ON CONFLICT (%s) DO UPDATE SET %s"
          table_q
          (String.concat ", " (List.map quote_identifier all_cols))
          (String.concat ", " placeholders)
          (String.concat ", " (List.map quote_identifier key_cols))
          (String.concat ", " updates)
      in
      Db.q_conn_unit ~params:all_vals connection sql
    end
    else begin
      let n_keys = List.length key_cols in
      let where_parts =
        List.mapi
          (fun i col ->
            let cast = List.nth key_casts i in
            Printf.sprintf "%s = $%d::%s" (quote_identifier col) (i + 1) cast)
          key_cols
      in
      let set_parts =
        Printf.sprintf "%s = %s - 1" (quote_identifier count_col)
          (quote_identifier count_col)
        :: List.mapi
             (fun i (col, _) ->
               Printf.sprintf "%s = %s - $%d::bigint"
                 (quote_identifier col) (quote_identifier col)
                 (n_keys + i + 1))
             sum_fields
      in
      let params =
        key_vals @ List.map (fun (_, n) -> V.of_int64 n) sum_fields
      in
      let sql =
        Printf.sprintf "UPDATE %s SET %s WHERE %s RETURNING %s"
          table_q
          (String.concat ", " set_parts)
          (String.concat " AND " where_parts)
          (quote_identifier count_col)
      in
      match Db.q_conn ~params connection sql with
      | [ row ] when required_int row 0 <= 0 ->
          let del_sql =
            Printf.sprintf "DELETE FROM %s WHERE %s" table_q
              (String.concat " AND " where_parts)
          in
          Db.q_conn_unit ~params:key_vals connection del_sql
      | _ -> ()
    end

let apply_projection_delta connection schemas (proj : Declarative.t)
    ~entity ~old_opt ~new_opt ~seq =
  let _, target =
    schema_by_version schemas ~name:proj.schema ~version:proj.version
  in
  let lens_entry = function
    | None -> None
    | Some (src_schema, doc, s, author, at) -> (
        match lens_document schemas ~source:src_schema ~target doc with
        | Ok lensed -> Some (lensed, s, author, at)
        | Error error -> fail (Invalid_lens error))
  in
  let old_lensed = lens_entry old_opt in
  let new_lensed = lens_entry new_opt in
  if is_aggregate_projection proj then begin
    Option.iter
      (apply_agg_projection_step connection proj ~target ~entity ~sign:(-1))
      old_lensed;
    Option.iter
      (apply_agg_projection_step connection proj ~target ~entity ~sign:1)
      new_lensed
  end
  else apply_row_projection_delta connection proj ~target ~entity new_lensed;
  Db.q_conn_unit
    ~params:[ V.of_int64 (Int64.of_int seq); V.of_string proj.name ]
    connection
    "UPDATE midden_projections SET cursor_seq = $1 WHERE name = $2"

let load_projections_for_schema connection schema_name =
  Db.q_conn ~params:[ V.of_string schema_name ] connection
    "SELECT form_bytes FROM midden_projections WHERE schema_name = $1 \
     ORDER BY name"
  |> List.map (fun row ->
         let form = decode_csexp (V.to_binary_exn (column row 0)) in
         match Declarative.of_csexp form with
         | Ok proj -> proj
         | Error err -> fail (Corrupt (Declarative.string_of_error err)))

let current_max_local_seq connection =
  match
    Db.q_conn ~params:[ V.of_string local_ns ] connection
      "SELECT COALESCE(MAX(seq), 0) FROM midden_commits WHERE namespace = $1"
  with
  | [ row ] -> required_int row 0
  | _ -> 0

let replay_projection_conn connection schemas (proj : Declarative.t) =
  let _, target =
    schema_by_version schemas ~name:proj.schema ~version:proj.version
  in
  Db.q_conn_unit connection
    (Printf.sprintf "DELETE FROM %s" (quote_identifier proj.name));
  let hashes = schema_hashes_for schemas proj.schema in
  let params =
    [ V.of_string local_ns; V.of_list (List.map V.of_string hashes) ]
  in
  Db.q_conn ~params connection
    ("SELECT h.entity::text, h.schema, c.seq, c.author, " ^ at_expression "c"
   ^ ", v.bytes FROM midden_heads h JOIN midden_commits c ON c.seq = h.seq \
      JOIN midden_values v ON v.hash = c.head WHERE h.namespace = $1 AND \
      h.head IS NOT NULL AND h.schema = ANY($2::text[]) ORDER BY c.seq")
  |> List.iter (fun row ->
         let entity = required_text row 0 in
         let stored = schema_by_hash schemas (required_text row 1) in
         let seq = required_int row 2 in
         let author = required_text row 3 in
         let at = required_text row 4 in
         let doc = decode_csexp (V.to_binary_exn (column row 5)) in
         let lensed =
           match lens_document schemas ~source:stored ~target doc with
           | Ok d -> d
           | Error err -> fail (Invalid_lens err)
         in
         if is_aggregate_projection proj then
           apply_agg_projection_step connection proj ~target ~entity ~sign:1
             (lensed, seq, author, at)
         else
           apply_row_projection_delta connection proj ~target ~entity
             (Some (lensed, seq, author, at)));
  let cursor_seq = current_max_local_seq connection in
  Db.q_conn_unit
    ~params:[ V.of_int64 (Int64.of_int cursor_seq); V.of_string proj.name ]
    connection
    "UPDATE midden_projections SET cursor_seq = $1 WHERE name = $2";
  cursor_seq

let define_projection pool form =
  run (fun () ->
      let proj =
        match Declarative.of_csexp form with
        | Ok p -> p
        | Error err -> fail (Bad_projection (Declarative.string_of_error err))
      in
      let form_hash = Declarative.form_hash proj in
      let form_bytes = Csexp.encode (Declarative.to_csexp proj) in
      Db.with_tx pool (fun connection ->
          advisory_lock connection;
          match
            Db.q_conn ~params:[ V.of_string proj.name ] connection
              "SELECT form_hash, cursor_seq FROM midden_projections WHERE \
               name = $1"
          with
          | [ row ] when String.equal (required_text row 0) form_hash ->
              {
                name = proj.name;
                form_hash;
                schema_name = proj.schema;
                schema_version = proj.version;
                cursor_seq = required_int row 1;
              }
          | _ ->
              let schemas = load_schemas connection in
              let target = validate_projection_spec connection schemas proj in
              create_projection_table connection proj target;
              Db.q_conn_unit
                ~params:
                  [ V.of_string proj.name; V.of_string form_hash;
                    V.of_binary form_bytes; V.of_string proj.schema;
                    V.of_int proj.version; V.of_int64 0L ]
                connection
                "INSERT INTO midden_projections (name, form_hash, form_bytes, \
                 schema_name, schema_version, cursor_seq) VALUES ($1, $2, $3, \
                 $4, $5, $6) ON CONFLICT (name) DO UPDATE SET form_hash = \
                 EXCLUDED.form_hash, form_bytes = EXCLUDED.form_bytes, \
                 schema_name = EXCLUDED.schema_name, schema_version = \
                 EXCLUDED.schema_version, cursor_seq = 0";
              let cursor_seq = replay_projection_conn connection schemas proj in
              {
                name = proj.name;
                form_hash;
                schema_name = proj.schema;
                schema_version = proj.version;
                cursor_seq;
              }))

let rebuild_projection pool ~name =
  run (fun () ->
      Db.with_tx pool (fun connection ->
          advisory_lock connection;
          match
            Db.q_conn ~params:[ V.of_string name ] connection
              "SELECT form_bytes FROM midden_projections WHERE name = $1"
          with
          | [] -> fail (Unknown_projection name)
          | [ row ] ->
              let form = decode_csexp (V.to_binary_exn (column row 0)) in
              let proj =
                match Declarative.of_csexp form with
                | Ok p -> p
                | Error err -> fail (Corrupt (Declarative.string_of_error err))
              in
              let schemas = load_schemas connection in
              ignore (replay_projection_conn connection schemas proj)
          | _ -> fail (Corrupt ("multiple projections named " ^ name))))

let list_projections pool =
  run (fun () ->
      Db.q pool
        "SELECT name, form_hash, schema_name, schema_version, cursor_seq \
         FROM midden_projections ORDER BY name"
      |> List.map (fun row ->
             {
               name = required_text row 0;
               form_hash = required_text row 1;
               schema_name = required_text row 2;
               schema_version = required_int row 3;
               cursor_seq = required_int row 4;
             }))

(* -- writes ---------------------------------------------------------- *)

type registered = { name : string; version : int; hash : string }

let register_schema pool form =
  run (fun () ->
      let schema =
        match Schema.of_csexp form with
        | Ok schema -> schema
        | Error error -> fail (Invalid_document error)
      in
      check_schema_name schema;
      let hash = Borge_binding.schema_hash schema in
      let canonical = Csexp.encode (Schema.to_csexp schema) in
      Db.with_tx pool (fun connection ->
          advisory_lock connection;
          match schema_ref_conn connection schema.Schema.name with
          | Some (registered_hash, _) when String.equal registered_hash hash ->
              Db.q_conn_unit
                ~params:
                  [ V.of_string schema.Schema.name;
                    V.of_int schema.Schema.version; V.of_string hash ]
                connection
                "INSERT INTO midden_schema_versions (name, version, hash) \
                 VALUES ($1, $2, $3) ON CONFLICT (name, version) DO NOTHING";
              if not (default_view_exists connection schema.Schema.name) then begin
                let schemas = load_schemas connection in
                ignore (create_default_view connection schema hash);
                replay_into connection ~table:schema.Schema.name ~schema schemas
              end;
              { name = schema.Schema.name; version = schema.Schema.version; hash }
          | Some (registered_hash, registered_version) ->
              let registered = schema_of_hash_conn connection registered_hash in
              if schema.Schema.version <= registered_version then
                fail
                  (Schema_conflict
                     {
                       name = schema.Schema.name;
                       registered = registered_hash;
                       requested = hash;
                     });
              (match Schema.lens_total registered schema with
              | Ok () -> ()
              | Error error -> fail (Invalid_lens error));
              Db.q_conn_unit
                ~params:
                  [ V.of_string hash; V.of_binary canonical; V.of_string "schema" ]
                connection
                "INSERT INTO midden_values (hash, bytes, kind) VALUES ($1, $2, \
                 $3) ON CONFLICT (hash) DO NOTHING";
              Db.q_conn_unit
                ~params:
                  [ V.of_string schema.Schema.name;
                    V.of_int schema.Schema.version; V.of_string hash ]
                connection
                "INSERT INTO midden_schema_versions (name, version, hash) \
                 VALUES ($1, $2, $3) ON CONFLICT (name, version) DO NOTHING";
              let schemas = load_schemas connection in
              swap_default_view connection ~schema ~hash schemas;
              Db.q_conn_unit
                ~params:
                  [ V.of_string hash; V.of_int schema.Schema.version;
                    V.of_string schema.Schema.name ]
                connection
                "UPDATE midden_schema_refs SET hash = $1, version = $2 WHERE \
                 name = $3";
              { name = schema.Schema.name; version = schema.Schema.version; hash }
          | None ->
              (match schema.Schema.lens with
              | Some _ ->
                  fail
                    (Invalid_lens
                       (Schema.Lens_source
                          "a new schema name cannot declare a from clause"))
              | None -> ());
              Db.q_conn_unit
                ~params:
                  [ V.of_string hash; V.of_binary canonical; V.of_string "schema" ]
                connection
                "INSERT INTO midden_values (hash, bytes, kind) VALUES ($1, $2, \
                 $3) ON CONFLICT (hash) DO NOTHING";
              Db.q_conn_unit
                ~params:
                  [ V.of_string schema.Schema.name;
                    V.of_int schema.Schema.version; V.of_string hash ]
                connection
                "INSERT INTO midden_schema_versions (name, version, hash) \
                 VALUES ($1, $2, $3) ON CONFLICT (name, version) DO NOTHING";
              ignore (create_default_view connection schema hash);
              Db.q_conn_unit
                ~params:
                  [ V.of_string schema.Schema.name; V.of_string hash;
                    V.of_int schema.Schema.version ]
                connection
                "INSERT INTO midden_schema_refs (name, hash, version) VALUES \
                 ($1, $2, $3)";
              { name = schema.Schema.name; version = schema.Schema.version; hash }))

type receipt = { seq : int; tx : string; at : string; head : string }

type delete_receipt = { seq : int; tx : string; at : string }

type stored = {
  seq : int;
  entity : string;
  author : string;
  actor : string option;
  reason : string option;
  schema : string;
  tx : string;
  at : string;
  document : Csexp.t;
}

type write = {
  entity : string;
  prev : string option;
  schema : string;
  reason : string option;
  document : Csexp.t;
}

type prepared = {
  entity : string;
  prev : string option;
  schema_hash : string;
  schema : Schema.schema;
  reason : string option;
  view_schema : Schema.schema;
  view_document : Csexp.t;
  bytes : string;
  head : string;
}

let prepare_write connection (write : write) =
  let entity = canonical_entity write.entity in
  let schema = schema_of_hash_conn connection write.schema in
  let document =
    match Schema.validate_document schema write.document with
    | Ok document -> document
    | Error error -> fail (Invalid_document error)
  in
  let view_hash, view_schema = registered_schema connection schema.Schema.name in
  let view_document =
    if String.equal view_hash write.schema then document
    else
      let schemas = load_schemas connection in
      match lens_document schemas ~source:schema ~target:view_schema document with
      | Ok document -> document
      | Error error -> fail (Invalid_lens error)
  in
  let bytes = Csexp.encode document in
  {
    entity;
    prev = write.prev;
    schema_hash = write.schema;
    schema;
    reason = normalize_optional write.reason;
    view_schema;
    view_document;
    bytes;
    head = sha256 bytes;
  }

let current_head_and_schema connection ~namespace entity =
  match
    Db.q_conn
      ~params:[ V.of_string namespace; V.of_string entity ]
      connection
      "SELECT head, schema FROM midden_heads WHERE namespace = $1 AND \
       entity = $2::uuid"
  with
  | [] -> (None, None)
  | [ row ] -> (optional_text row 0, optional_text row 1)
  | _ -> fail (Corrupt ("multiple heads for " ^ entity))

let current_live_entry connection ~namespace entity =
  match
    Db.q_conn
      ~params:[ V.of_string namespace; V.of_string entity ]
      connection
      ("SELECT h.schema, c.seq, c.author, " ^ at_expression "c"
     ^ ", v.bytes FROM midden_heads h JOIN midden_commits c ON c.seq = h.seq \
        JOIN midden_values v ON v.hash = c.head WHERE h.namespace = $1 AND \
        h.entity = $2::uuid AND h.head IS NOT NULL")
  with
  | [] -> None
  | [ row ] ->
      let schema_hash = required_text row 0 in
      let seq = required_int row 1 in
      let author = required_text row 2 in
      let at = required_text row 3 in
      let doc = decode_csexp (V.to_binary_exn (column row 4)) in
      let schema = schema_of_hash_conn connection schema_hash in
      Some (schema, doc, seq, author, at)
  | _ -> fail (Corrupt ("multiple live heads for " ^ entity))

let next_seq connection =
  match
    Db.q_conn connection "SELECT COALESCE(MAX(seq), 0) + 1 FROM midden_commits"
  with
  | [ row ] -> required_int row 0
  | _ -> fail (Corrupt "the sequence query returned no row")

let last_chain connection ~namespace =
  match
    Db.q_conn ~params:[ V.of_string namespace ] connection
      "SELECT chain FROM midden_commits WHERE namespace = $1 \
       ORDER BY seq DESC LIMIT 1"
  with
  | [] -> None
  | [ row ] -> Some (required_text row 0)
  | _ -> fail (Corrupt "the chain query returned multiple rows")

let metadata connection =
  match
    Db.q_conn connection ("SELECT gen_random_uuid()::text, " ^ Db.at_sql)
  with
  | [ row ] -> (required_text row 0, required_text row 1)
  | _ -> fail (Corrupt "the metadata query returned no row")

let apply_writes pool ~author ~actor writes =
  match writes with
  | [] -> []
  | _ ->
      if String.equal author "" then
        fail (Bad_attribution "author must not be empty");
      let actor = normalize_optional actor in
      Db.with_tx pool (fun connection ->
          advisory_lock connection;
          let seen = Hashtbl.create 8 in
          List.iter
            (fun (write : write) ->
              let entity = canonical_entity write.entity in
              if Hashtbl.mem seen entity then fail (Duplicate_write entity);
              Hashtbl.add seen entity ())
            writes;
          let prepared = List.map (prepare_write connection) writes in
          let old_entries =
            List.map
              (fun prepared ->
                let current_head, current_schema =
                  current_head_and_schema connection ~namespace:local_ns
                    prepared.entity
                in
                if current_head <> prepared.prev then
                  fail
                    (Conflict { entity = prepared.entity; head = current_head });
                (match current_schema with
                | None -> ()
                | Some current_hash ->
                    let current = schema_of_hash_conn connection current_hash in
                    if
                      not
                        (String.equal current.Schema.name
                           prepared.schema.Schema.name)
                    then
                      fail
                        (Schema_change
                           {
                             entity = prepared.entity;
                             current = current_hash;
                             requested = prepared.schema_hash;
                           })
                    else if
                      prepared.schema.Schema.version < current.Schema.version
                    then
                      fail
                        (Schema_change
                           {
                             entity = prepared.entity;
                             current = current_hash;
                             requested = prepared.schema_hash;
                           })
                    else if
                      prepared.schema.Schema.version = current.Schema.version
                      && not (String.equal prepared.schema_hash current_hash)
                    then
                      fail
                        (Schema_change
                           {
                             entity = prepared.entity;
                             current = current_hash;
                             requested = prepared.schema_hash;
                           })
                    else ());
                let projs =
                  load_projections_for_schema connection
                    prepared.schema.Schema.name
                in
                let old_entry =
                  if projs = [] then None
                  else
                    current_live_entry connection ~namespace:local_ns
                      prepared.entity
                in
                (prepared, projs, old_entry))
              prepared
          in
          let schemas_lazy = lazy (load_schemas connection) in
          let base_seq = next_seq connection in
          let prev_chain = last_chain connection ~namespace:local_ns in
          let tx, at = metadata connection in
          let chain = ref prev_chain in
          let last_seq = ref 0 in
          let receipts =
            List.mapi
              (fun index (prepared, projs, old_entry) ->
                let seq = base_seq + index in
                last_seq := seq;
                let this_chain =
                  Log_commits.chain_hash ~prev_chain:!chain
                    ~entity:prepared.entity ~prev:prepared.prev
                    ~head:(Some prepared.head)
                    ~schema:(Some prepared.schema_hash) ~author ~actor
                    ~reason:prepared.reason ~tx ~at
                in
                Db.q_conn_unit
                  ~params:
                    [ V.of_string prepared.head; V.of_binary prepared.bytes;
                      V.of_string "doc" ]
                  connection
                  "INSERT INTO midden_values (hash, bytes, kind) VALUES ($1, \
                   $2, $3) ON CONFLICT (hash) DO NOTHING";
                Db.q_conn_unit
                  ~params:
                    [ V.of_int64 (Int64.of_int seq);
                      V.of_string prepared.entity;
                      (match prepared.prev with
                      | Some hash -> V.of_string hash
                      | None -> V.null);
                      V.of_string prepared.head;
                      V.of_string prepared.schema_hash;
                      V.of_string author;
                      (match actor with
                      | Some actor -> V.of_string actor
                      | None -> V.null);
                      (match prepared.reason with
                      | Some reason -> V.of_string reason
                      | None -> V.null);
                      V.of_string tx; V.of_string at; V.of_string this_chain;
                      V.of_string local_ns ]
                  connection
                  "INSERT INTO midden_commits (seq, entity, prev, head, \
                   schema, author, actor, reason, tx, at, chain, namespace) \
                   VALUES ($1, $2::uuid, $3, $4, $5, $6, $7, $8, $9::uuid, \
                   $10::timestamptz, $11, $12)";
                Db.q_conn_unit
                  ~params:
                    [ V.of_string local_ns; V.of_string prepared.entity;
                      V.of_string prepared.head;
                      V.of_string prepared.schema_hash;
                      V.of_int64 (Int64.of_int seq) ]
                  connection
                  "INSERT INTO midden_heads (namespace, entity, head, schema, \
                   seq) VALUES ($1, $2::uuid, $3, $4, $5) ON CONFLICT \
                   (namespace, entity) DO UPDATE SET head = EXCLUDED.head, \
                   schema = EXCLUDED.schema, seq = EXCLUDED.seq";
                project_row_into connection
                  ~table:prepared.view_schema.Schema.name
                  ~schema:prepared.view_schema ~head:(Some prepared.head)
                  ~entity:prepared.entity ~seq ~author ~at
                  prepared.view_document;
                if projs <> [] then begin
                  let schemas = Lazy.force schemas_lazy in
                  let doc = decode_csexp prepared.bytes in
                  let new_entry =
                    Some (prepared.schema, doc, seq, author, at)
                  in
                  List.iter
                    (fun proj ->
                      apply_projection_delta connection schemas proj
                        ~entity:prepared.entity ~old_opt:old_entry
                        ~new_opt:new_entry ~seq)
                    projs
                end;
                chain := Some this_chain;
                { seq; tx; at; head = prepared.head })
              old_entries
          in
          if !last_seq > 0 then notify_commit connection !last_seq;
          receipts)

let tx pool ~author ?actor writes =
  run (fun () -> apply_writes pool ~author ~actor writes)

let put pool ~entity ~prev ~schema ~author ?actor ?reason document =
  match tx pool ~author ?actor [ { entity; prev; schema; reason; document } ] with
  | Ok [ receipt ] -> Ok receipt
  | Ok receipts ->
      Error
        (Corrupt
           (Printf.sprintf "a single put returned %d receipts"
              (List.length receipts)))
  | Error _ as error -> error

let delete pool ~entity ~prev ~author ?actor ?reason () =
  run (fun () ->
      if String.equal author "" then
        fail (Bad_attribution "author must not be empty");
      let entity = canonical_entity entity in
      let actor = normalize_optional actor in
      let reason = normalize_optional reason in
      Db.with_tx pool (fun connection ->
          advisory_lock connection;
          let current_head, current_schema =
            current_head_and_schema connection ~namespace:local_ns entity
          in
          if current_head <> prev then
            fail (Conflict { entity; head = current_head });
          let old_entry =
            current_live_entry connection ~namespace:local_ns entity
          in
          let seq = next_seq connection in
          let prev_chain = last_chain connection ~namespace:local_ns in
          let tx, at = metadata connection in
          let this_chain =
            Log_commits.chain_hash ~prev_chain ~entity ~prev ~head:None
              ~schema:None ~author ~actor ~reason ~tx ~at
          in
          Db.q_conn_unit
            ~params:
              [ V.of_int64 (Int64.of_int seq);
                V.of_string entity;
                (match prev with Some h -> V.of_string h | None -> V.null);
                V.null; V.null;
                V.of_string author;
                (match actor with Some a -> V.of_string a | None -> V.null);
                (match reason with Some r -> V.of_string r | None -> V.null);
                V.of_string tx; V.of_string at; V.of_string this_chain;
                V.of_string local_ns ]
            connection
            "INSERT INTO midden_commits (seq, entity, prev, head, schema, \
             author, actor, reason, tx, at, chain, namespace) VALUES ($1, \
             $2::uuid, $3, $4, $5, $6, $7, $8, $9::uuid, $10::timestamptz, \
             $11, $12)";
          Db.q_conn_unit
            ~params:
              [ V.of_string local_ns; V.of_string entity; V.null; V.null;
                V.of_int64 (Int64.of_int seq) ]
            connection
            "INSERT INTO midden_heads (namespace, entity, head, schema, seq) \
             VALUES ($1, $2::uuid, $3, $4, $5) ON CONFLICT (namespace, entity) \
             DO UPDATE SET head = EXCLUDED.head, schema = EXCLUDED.schema, \
             seq = EXCLUDED.seq";
          (match (current_schema, old_entry) with
          | Some sh, Some (old_schema, _, _, _, _) ->
              let _ = sh in
              let _, view_schema =
                registered_schema connection old_schema.Schema.name
              in
              project_row_into connection ~table:view_schema.Schema.name
                ~schema:view_schema ?head:None ~entity ~seq ~author ~at
                (Csexp.List []);
              let projs =
                load_projections_for_schema connection old_schema.Schema.name
              in
              if projs <> [] then begin
                let schemas = load_schemas connection in
                List.iter
                  (fun proj ->
                    apply_projection_delta connection schemas proj ~entity
                      ~old_opt:old_entry ~new_opt:None ~seq)
                  projs
              end
          | _ -> ());
          notify_commit connection seq;
          { seq; tx; at }))

(* -- reads ----------------------------------------------------------- *)

let read_stored pool ~namespace ~entity version =
  run (fun () ->
      let entity = canonical_entity entity in
      Db.with_pool pool (fun connection ->
          match
            Db.q_conn
              ~params:[ V.of_string namespace; V.of_string entity ]
              connection
              ("SELECT " ^ commit_columns ^ ", v.bytes FROM midden_heads h \
                JOIN midden_commits c ON c.seq = h.seq \
                JOIN midden_values v ON v.hash = c.head \
                WHERE h.namespace = $1 AND h.entity = $2::uuid")
          with
          | [] -> None
          | [ row ] ->
              let commit = commit_of_row row in
              let stored_schema_hash =
                match commit.Log_commits.schema with
                | Some schema -> schema
                | None -> fail (Corrupt "a live commit has no schema")
              in
              let raw = decode_csexp (V.to_binary_exn (column row 11)) in
              let document, schema_hash =
                match version with
                | None -> (raw, stored_schema_hash)
                | Some wanted ->
                    let schemas = load_schemas connection in
                    let stored = schema_by_hash schemas stored_schema_hash in
                    let target_hash, target =
                      schema_by_version schemas ~name:stored.Schema.name
                        ~version:wanted
                    in
                    let document =
                      match lens_document schemas ~source:stored ~target raw with
                      | Ok document -> document
                      | Error error -> fail (Invalid_lens error)
                    in
                    (document, target_hash)
              in
              Some
                {
                  seq = commit.Log_commits.seq;
                  entity = commit.entity;
                  author = commit.author;
                  actor = commit.actor;
                  reason = commit.reason;
                  schema = schema_hash;
                  tx = commit.tx;
                  at = commit.at;
                  document;
                }
          | _ -> fail (Corrupt ("multiple head rows for " ^ entity))))

let get pool ~entity = read_stored pool ~namespace:local_ns ~entity None

let get_in pool ~namespace ~entity = read_stored pool ~namespace ~entity None

let get_as pool ~entity ~version =
  read_stored pool ~namespace:local_ns ~entity (Some version)

let history pool ~entity =
  run (fun () ->
      let entity = canonical_entity entity in
      Db.q
        ~params:[ V.of_string local_ns; V.of_string entity ]
        pool
        ("SELECT " ^ commit_columns ^ " FROM midden_commits c WHERE \
          c.namespace = $1 AND c.entity = $2::uuid ORDER BY c.seq DESC")
      |> List.map commit_of_row)

let head_in pool ~namespace ~entity =
  run (fun () ->
      let entity = canonical_entity entity in
      match
        Db.q
          ~params:[ V.of_string namespace; V.of_string entity ]
          pool
          "SELECT entity::text, head, schema, seq FROM midden_heads WHERE \
           namespace = $1 AND entity = $2::uuid"
      with
      | [] -> None
      | [ row ] ->
          Some
            {
              Log_refs.entity = required_text row 0;
              head = optional_text row 1;
              schema = optional_text row 2;
              seq = required_int row 3;
            }
      | _ -> fail (Corrupt ("multiple heads for " ^ entity)))

let head pool ~entity = head_in pool ~namespace:local_ns ~entity

let heads_in pool ~namespace =
  run (fun () ->
      Db.q ~params:[ V.of_string namespace ] pool
        "SELECT entity::text, head, schema, seq FROM midden_heads \
         WHERE namespace = $1 ORDER BY entity::text"
      |> List.map (fun row ->
             {
               Log_refs.entity = required_text row 0;
               head = optional_text row 1;
               schema = optional_text row 2;
               seq = required_int row 3;
             }))

let heads pool = heads_in pool ~namespace:local_ns

let rebuild_default_view pool ~schema =
  run (fun () ->
      Db.with_tx pool (fun connection ->
          advisory_lock connection;
          let requested = schema_of_hash_conn connection schema in
          let hash, target = registered_schema connection requested.Schema.name in
          let schemas = load_schemas connection in
          (* The default view is derived, so a rebuild recreates it when it is
             missing instead of raising on the replay. *)
          if not (default_view_exists connection target.Schema.name) then
            ignore (create_default_view connection target hash);
          Db.q_conn_unit connection
            (Printf.sprintf "DELETE FROM %s" (quote_identifier target.Schema.name));
          replay_into connection ~table:target.Schema.name ~schema:target schemas))

let rebuild_heads pool =
  run (fun () ->
      Db.with_tx pool (fun connection ->
          advisory_lock connection;
          Db.q_conn_unit connection "DELETE FROM midden_heads";
          Db.q_conn_unit connection
            "INSERT INTO midden_heads (namespace, entity, head, schema, seq) \
             SELECT DISTINCT ON (namespace, entity) namespace, entity, head, \
             schema, seq FROM midden_commits ORDER BY namespace, entity, \
             seq DESC"))

let rebuild_schema_refs pool =
  run (fun () ->
      Db.with_tx pool (fun connection ->
          advisory_lock connection;
          Db.q_conn_unit connection "DELETE FROM midden_schema_refs";
          Db.q_conn_unit connection
            "INSERT INTO midden_schema_refs (name, hash, version) \
             SELECT DISTINCT ON (name) name, hash, version FROM \
             midden_schema_versions ORDER BY name, version DESC"))

(* -- durable subscriptions ------------------------------------------- *)

type subscription_event = {
  commit : Log_commits.t;
  schema_name : string option;
  document : Csexp.t option;
}

let string_list_of_pg_array col =
  match V.to_list col with
  | None -> []
  | Some items -> List.filter_map V.to_string items

let cursor_of_row row =
  {
    Subscriptions.name = required_text row 0;
    after = required_int row 1;
    schemas = string_list_of_pg_array (column row 2);
  }

let subscribe pool ~name ~after ~schemas =
  run (fun () ->
      if String.equal name "" then
        fail (Bad_subscription "subscription name is empty");
      if after < 0 then
        fail (Bad_subscription "after must be non-negative");
      let schemas = List.sort_uniq String.compare schemas in
      Db.with_tx pool (fun connection ->
          match
            Db.q_conn ~params:[ V.of_string name ] connection
              "SELECT name, after_seq, schemas FROM midden_cursors WHERE \
               name = $1"
          with
          | [ row ] ->
              let existing = cursor_of_row row in
              if existing.schemas = schemas then existing
              else
                fail
                  (Bad_subscription
                     (Printf.sprintf
                        "cursor %S already exists with different schemas" name))
          | [] ->
              Db.q_conn_unit
                ~params:
                  [ V.of_string name; V.of_int64 (Int64.of_int after);
                    V.of_list (List.map V.of_string schemas) ]
                connection
                "INSERT INTO midden_cursors (name, after_seq, schemas) \
                 VALUES ($1, $2, $3::text[])";
              { Subscriptions.name; after; schemas }
          | _ -> fail (Corrupt ("multiple cursors for " ^ name))))

let cursor_status pool ~name =
  run (fun () ->
      match
        Db.q ~params:[ V.of_string name ] pool
          "SELECT name, after_seq, schemas FROM midden_cursors WHERE name = $1"
      with
      | [] -> None
      | [ row ] -> Some (cursor_of_row row)
      | _ -> fail (Corrupt ("multiple cursors for " ^ name)))

let poll pool ~name ?(limit = 100) () =
  run (fun () ->
      if limit < 0 then fail (Bad_subscription "limit must be non-negative");
      Db.with_pool pool (fun connection ->
          let cursor =
            match
              Db.q_conn ~params:[ V.of_string name ] connection
                "SELECT name, after_seq, schemas FROM midden_cursors WHERE \
                 name = $1"
            with
            | [] -> fail (Unknown_cursor name)
            | [ row ] -> cursor_of_row row
            | _ -> fail (Corrupt ("multiple cursors for " ^ name))
          in
          let params =
            [ V.of_string local_ns;
              V.of_int64 (Int64.of_int cursor.after);
              V.of_list (List.map V.of_string cursor.schemas);
              V.of_int64 (Int64.of_int limit) ]
          in
          Db.q_conn ~params connection
            ("SELECT " ^ commit_columns
           ^ ", sv.name, v.bytes FROM midden_commits c \
              LEFT JOIN midden_schema_versions sv ON sv.hash = c.schema \
              LEFT JOIN midden_values v ON v.hash = c.head \
              WHERE c.namespace = $1 AND c.seq > $2 AND \
              ($3::text[] = '{}'::text[] OR sv.name = ANY($3::text[]) OR \
               (c.schema IS NULL AND EXISTS (\
                 SELECT 1 FROM midden_commits pc \
                 JOIN midden_schema_versions psv ON psv.hash = pc.schema \
                 WHERE pc.namespace = $1 AND pc.entity = c.entity \
                   AND pc.seq < c.seq AND psv.name = ANY($3::text[])))) \
              ORDER BY c.seq ASC LIMIT $4")
          |> List.map (fun row ->
                 let commit = commit_of_row row in
                 let schema_name = optional_text row 11 in
                 let document =
                   match optional_binary row 12 with
                   | None -> None
                   | Some b -> Some (decode_csexp b)
                 in
                 { commit; schema_name; document })))

let ack pool ~name ~seq =
  run (fun () ->
      Db.with_tx pool (fun connection ->
          match
            Db.q_conn ~params:[ V.of_string name ] connection
              "SELECT name, after_seq, schemas FROM midden_cursors WHERE \
               name = $1 FOR UPDATE"
          with
          | [] -> fail (Unknown_cursor name)
          | [ row ] ->
              let cursor = cursor_of_row row in
              if seq < cursor.after then
                fail (Stale_ack { name; have = cursor.after; got = seq });
              Db.q_conn_unit
                ~params:[ V.of_int64 (Int64.of_int seq); V.of_string name ]
                connection
                "UPDATE midden_cursors SET after_seq = $1, updated_at = now() \
                 WHERE name = $2";
              { cursor with after = seq }
          | _ -> fail (Corrupt ("multiple cursors for " ^ name))))

(* -- peer sync and commit windows ------------------------------------ *)

type commit_window_row = {
  commit : Log_commits.t;
  prev_chain : string option;
  schema_bytes : string option;
  doc_bytes : string option;
}

let commits_window pool ?(namespace = local_ns) ?(schemas = []) ~after_seq
    ~limit () =
  run (fun () ->
      let params =
        [ V.of_string namespace;
          V.of_int64 (Int64.of_int after_seq);
          V.of_list (List.map V.of_string schemas);
          V.of_int64 (Int64.of_int limit) ]
      in
      Db.q ~params pool
        "WITH ordered AS ( \
           SELECT c.seq, c.entity::text AS entity, c.prev, c.head, c.schema, \
                  c.author, c.actor, c.reason, c.tx::text AS tx, \
                  to_char(c.at AT TIME ZONE 'UTC', \
                          'YYYY-MM-DD\"T\"HH24:MI:SS\"Z\"') AS at_str, \
                  c.chain, \
                  LAG(c.chain) OVER (PARTITION BY c.namespace \
                                     ORDER BY c.seq) AS prev_chain, \
                  sv.name AS schema_name, \
                  vs.bytes AS schema_bytes, \
                  vd.bytes AS doc_bytes \
           FROM midden_commits c \
           LEFT JOIN midden_schema_versions sv ON sv.hash = c.schema \
           LEFT JOIN midden_values vs ON vs.hash = c.schema \
           LEFT JOIN midden_values vd ON vd.hash = c.head \
           WHERE c.namespace = $1 \
         ) \
         SELECT seq, entity, prev, head, schema, author, actor, reason, tx, \
                at_str, chain, prev_chain, schema_bytes, doc_bytes \
         FROM ordered \
         WHERE seq > $2 AND \
               ($3::text[] = '{}'::text[] OR schema_name = ANY($3::text[]) OR \
                (schema IS NULL AND EXISTS (\
                  SELECT 1 FROM midden_commits pc \
                  JOIN midden_schema_versions psv ON psv.hash = pc.schema \
                  WHERE pc.namespace = $1 AND pc.entity::text = ordered.entity \
                    AND pc.seq < ordered.seq AND psv.name = ANY($3::text[])))) \
         ORDER BY seq ASC LIMIT $4"
      |> List.map (fun row ->
             let commit = commit_of_row row in
             let prev_chain = optional_text row 11 in
             let schema_bytes = optional_binary row 12 in
             let doc_bytes = optional_binary row 13 in
             { commit; prev_chain; schema_bytes; doc_bytes }))

let apply_peer_window pool ~peer ?(blobs = []) rows =
  run (fun () ->
      if String.equal peer "" || String.equal peer local_ns then
        fail (Bad_attribution ("invalid peer name: " ^ peer));
      let namespace = "ns/" ^ peer in
      List.iter
        (fun (h, b) ->
          if not (String.equal (sha256 b) h) then
            fail (Corrupt ("peer blob hash mismatch for " ^ h)))
        blobs;
      List.iter
        (fun (r : commit_window_row) ->
          let c = r.commit in
          let entity = canonical_entity c.entity in
          let expected =
            Log_commits.chain_hash ~prev_chain:r.prev_chain ~entity
              ~prev:c.prev ~head:c.head ~schema:c.schema ~author:c.author
              ~actor:c.actor ~reason:c.reason ~tx:c.tx ~at:c.at
          in
          if not (String.equal expected c.chain) then
            fail
              (Corrupt
                 (Printf.sprintf "peer %s commit seq %d chain mismatch" peer
                    c.seq));
          (match (c.head, r.doc_bytes) with
          | Some h, Some b ->
              if not (String.equal (sha256 b) h) then
                fail (Corrupt ("peer doc hash mismatch for " ^ h))
          | _ -> ());
          match (c.schema, r.schema_bytes) with
          | Some s, Some b ->
              if not (String.equal (sha256 b) s) then
                fail (Corrupt ("peer schema hash mismatch for " ^ s))
          | _ -> ())
        rows;
      Db.with_tx pool (fun connection ->
          advisory_lock connection;
          List.iter
            (fun (h, b) ->
              Db.q_conn_unit
                ~params:[ V.of_string h; V.of_binary b; V.of_string "blob" ]
                connection
                "INSERT INTO midden_values (hash, bytes, kind) VALUES \
                 ($1, $2, $3) ON CONFLICT (hash) DO NOTHING")
            blobs;
          let applied = ref 0 in
          let previous_chain = ref (last_chain connection ~namespace) in
          List.iter
            (fun (r : commit_window_row) ->
              let c = r.commit in
              let exists =
                Db.q_conn
                  ~params:[ V.of_string namespace; V.of_string c.chain ]
                  connection
                  "SELECT 1 FROM midden_commits WHERE namespace = $1 AND \
                   chain = $2"
              in
              if exists = [] then begin
                (* A verifiable window continues the peer namespace's stored
                   chain: the row's prev_chain is the last chain this
                   namespace holds. An internally consistent row that is
                   spliced onto a different prefix is refused before any
                   row, seq, or head lands. *)
                if r.prev_chain <> !previous_chain then
                  fail
                    (Corrupt
                       (Printf.sprintf
                          "peer %s commit seq %d does not extend the stored \
                           chain"
                          peer c.seq));
                (match (c.schema, r.schema_bytes) with
                | Some s, Some b ->
                    (* Store peer-replicated schema bytes as kind='blob' and do
                       NOT register them into global midden_schema_versions, so
                       an untrusted peer can never poison local load_schemas. *)
                    Db.q_conn_unit
                      ~params:
                        [ V.of_string s; V.of_binary b; V.of_string "blob" ]
                      connection
                      "INSERT INTO midden_values (hash, bytes, kind) VALUES \
                       ($1, $2, $3) ON CONFLICT (hash) DO NOTHING"
                | _ -> ());
                (match (c.head, r.doc_bytes) with
                | Some h, Some b ->
                    Db.q_conn_unit
                      ~params:
                        [ V.of_string h; V.of_binary b; V.of_string "doc" ]
                      connection
                      "INSERT INTO midden_values (hash, bytes, kind) VALUES \
                       ($1, $2, $3) ON CONFLICT (hash) DO NOTHING"
                | _ -> ());
                let seq = next_seq connection in
                let entity = canonical_entity c.entity in
                Db.q_conn_unit
                  ~params:
                    [ V.of_int64 (Int64.of_int seq);
                      V.of_string entity;
                      (match c.prev with Some p -> V.of_string p | None -> V.null);
                      (match c.head with Some h -> V.of_string h | None -> V.null);
                      (match c.schema with Some s -> V.of_string s | None -> V.null);
                      V.of_string c.author;
                      (match c.actor with Some a -> V.of_string a | None -> V.null);
                      (match c.reason with Some x -> V.of_string x | None -> V.null);
                      V.of_string c.tx; V.of_string c.at; V.of_string c.chain;
                      V.of_string namespace ]
                  connection
                  "INSERT INTO midden_commits (seq, entity, prev, head, \
                   schema, author, actor, reason, tx, at, chain, namespace) \
                   VALUES ($1, $2::uuid, $3, $4, $5, $6, $7, $8, $9::uuid, \
                   $10::timestamptz, $11, $12)";
                Db.q_conn_unit
                  ~params:
                    [ V.of_string namespace; V.of_string entity;
                      (match c.head with Some h -> V.of_string h | None -> V.null);
                      (match c.schema with Some s -> V.of_string s | None -> V.null);
                      V.of_int64 (Int64.of_int seq) ]
                  connection
                  "INSERT INTO midden_heads (namespace, entity, head, schema, \
                   seq) VALUES ($1, $2::uuid, $3, $4, $5) ON CONFLICT \
                   (namespace, entity) DO UPDATE SET head = EXCLUDED.head, \
                   schema = EXCLUDED.schema, seq = EXCLUDED.seq";
                previous_chain := Some c.chain;
                incr applied
              end)
            rows;
          !applied))
