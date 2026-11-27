(* Midden_store.Store: the durable M1 write path.

   commits plus values are the write truth. heads and schema_refs are
   derived indexes; rebuild_heads proves the head index can be discarded
   and folded back from commits. Every write serializes on one
   transaction-scoped advisory lock, so the global sequence is allocated
   in commit-visibility order and the log chain has one prefix hash.

   This slice implements register-schema (including a same-name version
   rebuild-and-swap), put, tx, get (with an optional lensed version),
   history, head(s), rebuild-heads, and default-view rebuild. Projection
   execution beyond the default view and subscription delivery remain the
   store's next layers. *)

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

let ping = Db.ping

let advisory_lock connection =
  ignore
    (Db.q_conn ~params:[ V.of_int32 0x4D494454l ] connection
       "SELECT pg_advisory_xact_lock($1::bigint)")

let sha256 text = Digestif.SHA256.(to_hex (digest_string text))

let quote_identifier name =
  "\"" ^ String.concat "\"\"" (String.split_on_char '"' name) ^ "\""

(* PostgreSQL stores uuid canonically. Canonicalize before the conflict
   check, chain hash, and insert so a caller's uppercase spelling cannot
   produce a chain hash over bytes the stored row does not hold. *)
let canonical_entity entity =
  match Uuidm.of_string entity with
  | Some uuid -> Uuidm.to_string uuid
  | None -> fail (Bad_entity entity)

let normalize_optional = function Some "" -> None | value -> value

(* PostgreSQL identifiers are at most 63 bytes. The internal build and
   previous tables live under a reserved prefix derived from the schema
   name, so a user schema name can neither collide with them nor make two
   derived names truncate into one another. *)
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

(* -- row decoding ---------------------------------------------------- *)

let column row i = List.nth row i
let required_text row i = V.to_string_exn (column row i)
let optional_text row i = V.to_string (column row i)
let required_int row i = Int64.to_int (V.to_int64_exn (column row i))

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

(* Every registered schema is a value. schema_refs names the latest
   version per name; older versions stay reachable by hash and version so
   a lens chain can walk forward from any document. *)
type schemas = {
  by_hash : (string, Schema.schema) Hashtbl.t;
  by_version : (string * int, string * Schema.schema) Hashtbl.t;
}

let load_schemas connection =
  let by_hash = Hashtbl.create 16 in
  let by_version = Hashtbl.create 16 in
  Db.q_conn connection "SELECT hash, bytes FROM midden_values WHERE kind = 'schema'"
  |> List.iter (fun row ->
         let hash = required_text row 0 in
         let schema = schema_of_bytes (V.to_binary_exn (column row 1)) in
         Hashtbl.replace by_hash hash schema;
         let key = (schema.Schema.name, schema.Schema.version) in
         (match Hashtbl.find_opt by_version key with
         | Some (other, _) when not (String.equal other hash) ->
             fail
               (Corrupt
                  (Printf.sprintf "schema %s v%d has two stored hashes"
                     schema.Schema.name schema.Schema.version))
         | _ -> Hashtbl.replace by_version key (hash, schema)));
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
    Db.q_conn
      ~params:[ V.of_string hash ]
      connection
      "SELECT bytes FROM midden_values WHERE hash = $1 AND kind = 'schema'"
  with
  | [] -> fail (Unknown_schema hash)
  | [ row ] -> schema_of_bytes (V.to_binary_exn (column row 0))
  | _ -> fail (Corrupt ("multiple schema values for " ^ hash))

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

(* Lens a document forward from the schema it was written under to the
   version a reader or a default view wants. The chain is walked through
   the stored schema values, so an old document never needs rewriting.
   Backward lenses are not implemented (schema.borg: forward only in
   v1). *)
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

(* Primary-key constraint names are schema-wide in PostgreSQL. Building
   every new version under the same table name would collide, so each
   version pins a name derived from its content hash. *)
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
      let entries =
        match document with
        | Csexp.List entries ->
            List.map
              (function
                | Csexp.List [ Csexp.Atom key; value ] -> (key, value)
                | _ -> fail (Corrupt "a validated document is not a record"))
              entries
        | Csexp.Atom _ -> fail (Corrupt "a validated document is an atom")
      in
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

(* Replay every live head of this schema name into [table], lensing each
   document forward to the target version. The table may be the stable
   one (an explicit rebuild) or a build table (a version swap). *)
let replay_into connection ~table ~(schema : Schema.schema) schemas =
  let hashes = schema_hashes_for schemas schema.name in
  let params = [ V.of_list (List.map V.of_string hashes) ] in
  Db.q_conn ~params connection
    ("SELECT h.entity::text, h.schema, c.seq, c.author, " ^ at_expression "c"
   ^ ", v.bytes, c.head FROM midden_heads h JOIN midden_commits c ON c.seq = \
      h.seq JOIN midden_values v ON v.hash = c.head WHERE h.head IS NOT NULL \
      AND h.schema = ANY($1::text[]) ORDER BY c.seq")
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

(* Blue/green swap: build the new version beside the live table, replay
   into it, then repoint the stable name in the same transaction. Readers
   see the old table or the new one, never a mix. The build and replaced
   tables use the reserved midden_internal_ names; the replaced table is
   dropped by the next swap. *)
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

let current_head_and_schema connection entity =
  match
    Db.q_conn
      ~params:[ V.of_string entity ]
      connection
      "SELECT head, schema FROM midden_heads WHERE entity = $1::uuid"
  with
  | [] -> (None, None)
  | [ row ] -> (optional_text row 0, optional_text row 1)
  | _ -> fail (Corrupt ("multiple heads for " ^ entity))

let next_seq connection =
  match
    Db.q_conn connection "SELECT COALESCE(MAX(seq), 0) + 1 FROM midden_commits"
  with
  | [ row ] -> required_int row 0
  | _ -> fail (Corrupt "the sequence query returned no row")

let last_chain connection =
  match
    Db.q_conn connection
      "SELECT chain FROM midden_commits ORDER BY seq DESC LIMIT 1"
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

(* A group write is all or nothing. Every document is validated and
   every conflict is checked before the first row is written; the group
   shares one tx UUID and one timestamp, and its commits take consecutive
   seq values under the one advisory lock. *)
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
          List.iter
            (fun prepared ->
              let current_head, current_schema =
                current_head_and_schema connection prepared.entity
              in
              if current_head <> prepared.prev then
                fail (Conflict { entity = prepared.entity; head = current_head });
              match current_schema with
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
                  else ())
            prepared;
          let base_seq = next_seq connection in
          let prev_chain = last_chain connection in
          let tx, at = metadata connection in
          let chain = ref prev_chain in
          List.mapi
            (fun index prepared ->
              let seq = base_seq + index in
              let this_chain =
                Log_commits.chain_hash ~prev_chain:!chain ~entity:prepared.entity
                  ~prev:prepared.prev ~head:(Some prepared.head)
                  ~schema:(Some prepared.schema_hash) ~author ~actor
                  ~reason:prepared.reason ~tx ~at
              in
              Db.q_conn_unit
                ~params:
                  [ V.of_string prepared.head; V.of_binary prepared.bytes;
                    V.of_string "doc" ]
                connection
                "INSERT INTO midden_values (hash, bytes, kind) VALUES ($1, $2, \
                 $3) ON CONFLICT (hash) DO NOTHING";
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
                    V.of_string tx; V.of_string at; V.of_string this_chain ]
                connection
                "INSERT INTO midden_commits (seq, entity, prev, head, schema, \
                 author, actor, reason, tx, at, chain) VALUES ($1, $2::uuid, \
                 $3, $4, $5, $6, $7, $8, $9::uuid, $10::timestamptz, $11)";
              Db.q_conn_unit
                ~params:
                  [ V.of_string prepared.entity; V.of_string prepared.head;
                    V.of_string prepared.schema_hash;
                    V.of_int64 (Int64.of_int seq) ]
                connection
                "INSERT INTO midden_heads (entity, head, schema, seq) VALUES \
                 ($1::uuid, $2, $3, $4) ON CONFLICT (entity) DO UPDATE SET head \
                 = EXCLUDED.head, schema = EXCLUDED.schema, seq = EXCLUDED.seq";
              project_row_into connection
                ~table:prepared.view_schema.Schema.name
                ~schema:prepared.view_schema ~head:(Some prepared.head)
                ~entity:prepared.entity ~seq ~author ~at
                prepared.view_document;
              chain := Some this_chain;
              { seq; tx; at; head = prepared.head })
            prepared)

let tx pool ~author ?actor writes = run (fun () -> apply_writes pool ~author ~actor writes)

let put pool ~entity ~prev ~schema ~author ?actor ?reason document =
  match tx pool ~author ?actor [ { entity; prev; schema; reason; document } ] with
  | Ok [ receipt ] -> Ok receipt
  | Ok receipts ->
      Error
        (Corrupt
           (Printf.sprintf "a single put returned %d receipts"
              (List.length receipts)))
  | Error _ as error -> error

(* -- reads ----------------------------------------------------------- *)

let read_stored pool ~entity version =
  run (fun () ->
      let entity = canonical_entity entity in
      Db.with_pool pool (fun connection ->
          match
            Db.q_conn
              ~params:[ V.of_string entity ]
              connection
              ("SELECT " ^ commit_columns ^ ", v.bytes FROM midden_heads h \
                JOIN midden_commits c ON c.seq = h.seq \
                JOIN midden_values v ON v.hash = c.head \
                WHERE h.entity = $1::uuid")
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

let get pool ~entity = read_stored pool ~entity None

let get_as pool ~entity ~version = read_stored pool ~entity (Some version)

let history pool ~entity =
  run (fun () ->
      let entity = canonical_entity entity in
      Db.q
        ~params:[ V.of_string entity ]
        pool
        ("SELECT " ^ commit_columns ^ " FROM midden_commits c WHERE \
          c.entity = $1::uuid ORDER BY c.seq DESC")
      |> List.map commit_of_row)

let head pool ~entity =
  run (fun () ->
      let entity = canonical_entity entity in
      match
        Db.q
          ~params:[ V.of_string entity ]
          pool
          "SELECT entity::text, head, schema, seq FROM midden_heads WHERE \
           entity = $1::uuid"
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

let heads pool =
  run (fun () ->
      Db.q pool
        "SELECT entity::text, head, schema, seq FROM midden_heads ORDER BY \
         entity::text"
      |> List.map (fun row ->
             {
               Log_refs.entity = required_text row 0;
               head = optional_text row 1;
               schema = optional_text row 2;
               seq = required_int row 3;
             }))

(* A default view is derived. Dropping its rows and folding every live
   head back through the lens chain and the same projection code must
   reproduce it. The given hash names the schema; the table always
   reflects the currently registered version of that name. *)
let rebuild_default_view pool ~schema =
  run (fun () ->
      Db.with_tx pool (fun connection ->
          advisory_lock connection;
          let requested = schema_of_hash_conn connection schema in
          let _, target = registered_schema connection requested.Schema.name in
          let schemas = load_schemas connection in
          Db.q_conn_unit connection
            (Printf.sprintf "DELETE FROM %s" (quote_identifier target.Schema.name));
          replay_into connection ~table:target.Schema.name ~schema:target schemas))

(* Acceptance F1: the head index must be reproducible from commits alone. *)
let rebuild_heads pool =
  run (fun () ->
      Db.with_tx pool (fun connection ->
          advisory_lock connection;
          Db.q_conn_unit connection "DELETE FROM midden_heads";
          Db.q_conn_unit connection
            "INSERT INTO midden_heads (entity, head, schema, seq) SELECT \
             DISTINCT ON (entity) entity, head, schema, seq FROM \
             midden_commits ORDER BY entity, seq DESC"))
