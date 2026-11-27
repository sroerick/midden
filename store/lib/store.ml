(* Midden_store.Store: the durable M1 write path.

   commits plus values are the write truth. heads and schema_refs are
   derived indexes; rebuild_heads proves the head index can be discarded
   and folded back from commits. Every write serializes on one
   transaction-scoped advisory lock, so the global sequence is allocated
   in commit-visibility order and the log chain has one prefix hash.

   This slice implements register-schema, put, get, history, head(s), and
   rebuild-heads. Projection execution and subscription delivery remain
   the store's next layers. *)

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
  | Conflict of string option
  | Unknown_schema of string
  | Invalid_document of Schema.error
  | Bad_entity of string
  | Bad_attribution of string
  | Schema_change of { entity : string; current : string; requested : string }
  | Schema_conflict of { name : string; registered : string; requested : string }
  | Unsupported_default_view of string
  | Corrupt of string
  | Postgres of string

let string_of_error = function
  | Conflict head ->
      Printf.sprintf "conflict: current head is %s"
        (match head with None -> "none" | Some hash -> hash)
  | Unknown_schema hash -> Printf.sprintf "schema %S is not registered" hash
  | Invalid_document error -> Schema.string_of_error error
  | Bad_entity entity -> Printf.sprintf "%S is not a valid entity UUID" entity
  | Bad_attribution detail -> Printf.sprintf "bad attribution: %s" detail
  | Schema_change { entity; current; requested } ->
      Printf.sprintf
        "entity %s is committed under schema %s; this slice cannot change it \
         to %s"
        entity current requested
  | Schema_conflict { name; registered; requested } ->
      Printf.sprintf
        "schema %S is already registered as %s; registering %s needs \
         rebuild-and-swap, which this slice does not implement"
        name registered requested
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

let schema_of_hash_conn connection hash =
  match
    Db.q_conn ~params:[ V.of_string hash ] connection
      "SELECT bytes FROM midden_values WHERE hash = $1 AND kind = 'schema'"
  with
  | [] -> fail (Unknown_schema hash)
  | [ row ] -> schema_of_bytes (V.to_binary_exn (column row 0))
  | _ -> fail (Corrupt ("multiple schema values for " ^ hash))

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

let create_default_view connection (schema : Schema.schema) hash =
  let columns =
    match Default_views.column_plan schema with
    | Ok columns -> columns
    | Error (Default_views.Clash name) ->
        fail
          (Unsupported_default_view
             (Printf.sprintf "field %S shadows a metadata column" name))
  in
  let projected =
    List.filter
      (fun (column : Default_views.column) ->
        not
          (List.mem column.name [ "entity"; "seq"; "author"; "at" ]))
      columns
  in
  (match
     List.find_opt
       (fun (column : Default_views.column) -> column.typ = Default_views.Jsonb)
       projected
   with
  | Some column ->
      fail
        (Unsupported_default_view
           (Printf.sprintf
              "field %S maps to jsonb, whose document representation is not \
               defined yet"
              column.name))
  | None -> ());
  let definitions = List.map column_definition projected in
  let sql =
    Printf.sprintf "CREATE TABLE %s (%s, entity uuid PRIMARY KEY, seq bigint \
                    NOT NULL, author text NOT NULL, at timestamptz NOT NULL)"
      (quote_identifier schema.name)
      (String.concat ", " definitions)
  in
  Db.q_conn_unit connection sql;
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
  | _ ->
      fail
        (Unsupported_default_view "a validated list element changed shape")

let param_of_type typ value =
  match (typ, value) with
  | Schema.Atom atom_type, value -> param_of_atom atom_type value
  | Schema.Ref _, Csexp.Atom target -> V.of_string target
  | Schema.List atom_type, Csexp.List values ->
      V.of_list (List.map (param_of_atom atom_type) values)
  | _ ->
      fail
        (Unsupported_default_view "a validated document value changed shape")

let cast_of_sql_type = function
  | Default_views.Array element -> array_base element ^ "[]"
  | typ -> Default_views.string_of_sql_type typ

let project_row connection ~(schema : Schema.schema) ?head ~entity ~seq ~author
    ~at document =
  let table = quote_identifier schema.name in
  match head with
  | None ->
      Db.q_conn_unit
        ~params:[ V.of_string entity ]
        connection
        (Printf.sprintf "DELETE FROM %s WHERE entity = $1::uuid" table)
  | Some _ ->
      let document = decode_csexp document in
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
      let columns =
        match Default_views.column_plan schema with
        | Ok columns -> columns
        | Error (Default_views.Clash name) ->
            fail
              (Corrupt
                 (Printf.sprintf "registered schema shadows metadata field %S" name))
      in
      let field name =
        match List.find_opt (fun (field : Schema.field) -> field.name = name) schema.fields with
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
                  (Corrupt
                     (Printf.sprintf "validated document lacks %S" name)))
      in
      let names = List.map (fun (column : Default_views.column) -> column.name) columns in
      let values = List.map value_of columns in
      let casts = List.map (fun (column : Default_views.column) -> cast_of_sql_type column.typ) columns in
      let placeholders =
        List.mapi
          (fun index cast -> Printf.sprintf "$%d::%s" (index + 1) cast)
          casts
      in
      let updates =
        List.map
          (fun name -> Printf.sprintf "%s = EXCLUDED.%s" (quote_identifier name)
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

(* -- writes ---------------------------------------------------------- *)

type registered = { name : string; version : int; hash : string }

let register_schema pool form =
  run (fun () ->
      let schema =
        match Schema.of_csexp form with
        | Ok schema -> schema
        | Error error -> fail (Invalid_document error)
      in
      let hash = Borge_binding.schema_hash schema in
      let canonical = Csexp.encode (Schema.to_csexp schema) in
      Db.with_tx pool (fun connection ->
          advisory_lock connection;
          let existing =
            Db.q_conn
              ~params:[ V.of_string schema.name ]
              connection
              "SELECT hash, version FROM midden_schema_refs WHERE name = $1"
          in
          match existing with
          | [ row ] ->
              let registered = required_text row 0 in
              if String.equal registered hash then
                { name = schema.name; version = schema.version; hash }
              else
                fail
                  (Schema_conflict
                     { name = schema.name; registered; requested = hash })
          | [] ->
              Db.q_conn_unit
                ~params:
                  [ V.of_string hash; V.of_binary canonical; V.of_string "schema" ]
                connection
                "INSERT INTO midden_values (hash, bytes, kind) VALUES ($1, $2, \
                 $3) ON CONFLICT (hash) DO NOTHING";
              ignore (create_default_view connection schema hash);
              Db.q_conn_unit
                ~params:
                  [ V.of_string schema.name; V.of_string hash;
                    V.of_int schema.version ]
                connection
                "INSERT INTO midden_schema_refs (name, hash, version) VALUES \
                 ($1, $2, $3)";
              { name = schema.name; version = schema.version; hash }
          | _ -> fail (Corrupt ("multiple schema refs for " ^ schema.name))))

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

let put pool ~entity ~prev ~schema ~author ?actor ?reason document =
  run (fun () ->
      let entity = canonical_entity entity in
      if String.equal author "" then
        fail (Bad_attribution "author must not be empty");
      let actor = normalize_optional actor in
      let reason = normalize_optional reason in
      Db.with_tx pool (fun connection ->
          advisory_lock connection;
          let parsed_schema = schema_of_hash_conn connection schema in
          let document =
            match Schema.validate_document parsed_schema document with
            | Ok document -> document
            | Error error -> fail (Invalid_document error)
          in
          let bytes = Csexp.encode document in
          let head = sha256 bytes in
          let current_head, current_schema =
            match
              Db.q_conn
                ~params:[ V.of_string entity ]
                connection
                "SELECT head, schema FROM midden_heads WHERE entity = $1::uuid"
            with
            | [] -> (None, None)
            | [ row ] -> (optional_text row 0, optional_text row 1)
            | _ -> fail (Corrupt ("multiple heads for " ^ entity))
          in
          if current_head <> prev then fail (Conflict current_head);
          (match current_schema with
          | Some current when not (String.equal current schema) ->
              fail (Schema_change { entity; current; requested = schema })
          | _ -> ());
          let seq =
            match
              Db.q_conn connection
                "SELECT COALESCE(MAX(seq), 0) + 1 FROM midden_commits"
            with
            | [ row ] -> required_int row 0
            | _ -> fail (Corrupt "the sequence query returned no row")
          in
          let prev_chain =
            match
              Db.q_conn connection
                "SELECT chain FROM midden_commits ORDER BY seq DESC LIMIT 1"
            with
            | [] -> None
            | [ row ] -> Some (required_text row 0)
            | _ -> fail (Corrupt "the chain query returned multiple rows")
          in
          let meta =
            match
              Db.q_conn connection
                ("SELECT gen_random_uuid()::text, " ^ Db.at_sql)
            with
            | [ row ] -> (required_text row 0, required_text row 1)
            | _ -> fail (Corrupt "the metadata query returned no row")
          in
          let tx, at = meta in
          let chain =
            Log_commits.chain_hash ~prev_chain ~entity ~prev ~head:(Some head)
              ~schema:(Some schema) ~author ~actor ~reason ~tx ~at
          in
          Db.q_conn_unit
            ~params:[ V.of_string head; V.of_binary bytes; V.of_string "doc" ]
            connection
            "INSERT INTO midden_values (hash, bytes, kind) VALUES ($1, $2, $3) \
             ON CONFLICT (hash) DO NOTHING";
          Db.q_conn_unit
            ~params:
              [ V.of_int64 (Int64.of_int seq); V.of_string entity;
                (match prev with Some hash -> V.of_string hash | None -> V.null);
                V.of_string head; V.of_string schema; V.of_string author;
                (match actor with Some actor -> V.of_string actor | None -> V.null);
                (match reason with Some reason -> V.of_string reason | None -> V.null);
                V.of_string tx; V.of_string at; V.of_string chain ]
            connection
            "INSERT INTO midden_commits (seq, entity, prev, head, schema, author, \
             actor, reason, tx, at, chain) VALUES ($1, $2::uuid, $3, $4, $5, \
             $6, $7, $8, $9::uuid, $10::timestamptz, $11)";
          Db.q_conn_unit
            ~params:
              [ V.of_string entity; V.of_string head; V.of_string schema;
                V.of_int64 (Int64.of_int seq) ]
            connection
            "INSERT INTO midden_heads (entity, head, schema, seq) VALUES \
             ($1::uuid, $2, $3, $4) ON CONFLICT (entity) DO UPDATE SET head = \
             EXCLUDED.head, schema = EXCLUDED.schema, seq = EXCLUDED.seq";
          project_row connection ~schema:parsed_schema ~head:(Some head) ~entity
            ~seq ~author ~at bytes;
          { seq; tx; at; head }))

(* -- reads ----------------------------------------------------------- *)

let get pool ~entity =
  run (fun () ->
      let entity = canonical_entity entity in
      match
        Db.q
          ~params:[ V.of_string entity ]
          pool
          ("SELECT " ^ commit_columns ^ ", v.bytes FROM midden_heads h \
            JOIN midden_commits c ON c.seq = h.seq \
            JOIN midden_values v ON v.hash = c.head \
            WHERE h.entity = $1::uuid")
      with
      | [] -> None
      | [ row ] ->
          let commit = commit_of_row row in
          Some
            {
              seq = commit.Log_commits.seq;
              entity = commit.entity;
              author = commit.author;
              actor = commit.actor;
              reason = commit.reason;
              schema =
                (match commit.schema with
                | Some schema -> schema
                | None -> fail (Corrupt "a live commit has no schema"));
              tx = commit.tx;
              at = commit.at;
              document = decode_csexp (V.to_binary_exn (column row 11));
            }
      | _ -> fail (Corrupt ("multiple head rows for " ^ entity)))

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
   head back through the same projection code must reproduce it. *)
let rebuild_default_view pool ~schema =
  run (fun () ->
      Db.with_tx pool (fun connection ->
          advisory_lock connection;
          let parsed = schema_of_hash_conn connection schema in
          Db.q_conn_unit connection
            (Printf.sprintf "DELETE FROM %s"
               (quote_identifier parsed.Schema.name));
          Db.q_conn
            ~params:[ V.of_string schema ]
            connection
            ("SELECT c.seq, c.entity::text, c.author, " ^ at_expression "c"
           ^ ", v.bytes FROM midden_heads h JOIN midden_commits c ON c.seq = h.seq \
              JOIN midden_values v ON v.hash = c.head WHERE c.schema = $1 ORDER BY c.seq")
          |> List.iter (fun row ->
                 project_row connection ~schema:parsed ~head:(Some "")
                   ~entity:(required_text row 1) ~seq:(required_int row 0)
                   ~author:(required_text row 2) ~at:(required_text row 3)
                   (V.to_binary_exn (column row 4)))))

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
