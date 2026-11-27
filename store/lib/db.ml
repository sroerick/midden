(* Midden_store.Db: the Postgres connection seam.

   Midden's durable store is the stack's own pure pgx over Eio.Net. This
   module owns only configuration, a small fiber-safe pool, transactions,
   and the idempotent bootstrap of the storage tables. Domain decisions
   live in Midden and Store.

   Env contract:
     MIDDEN_DB_HOST  socket directory or TCP host, default /tmp
     MIDDEN_DB_PORT  postgres port, default 5438
     MIDDEN_DB_NAME  database, default midden
     MIDDEN_DB_USER  user, default midden

   The default port is deliberately separate from tuna's development
   clusters: midden must not share a write truth with another project. *)

module Pg = Pgx_eio
module V = Pgx.Value

exception Error of string

let error fmt = Printf.ksprintf (fun message -> raise (Error message)) fmt

type config = {
  host : string;
  port : int;
  database : string;
  user : string;
}

let config_from_env () =
  let get key default =
    match Sys.getenv_opt key with Some value -> value | None -> default
  in
  {
    host = get "MIDDEN_DB_HOST" "/tmp";
    port = int_of_string (get "MIDDEN_DB_PORT" "5438");
    database = get "MIDDEN_DB_NAME" "midden";
    user = get "MIDDEN_DB_USER" "midden";
  }

let connect_one cfg =
  (Pg.connect ~host:cfg.host ~port:cfg.port ~user:cfg.user
     ~database:cfg.database () : Pg.t)

type pool = {
  cfg : config;
  size : int;
  mutable free : Pg.t list;
  mutable created : int;
  mutex : Eio.Mutex.t;
  cond : Eio.Condition.t;
}

let init ?(size = 8) cfg =
  if size < 1 then invalid_arg "Midden_store.Db.init: size must be positive";
  {
    cfg;
    size;
    free = [];
    created = 0;
    mutex = Eio.Mutex.create ();
    cond = Eio.Condition.create ();
  }

(* Reserve a slot before connecting, so concurrent takers never create
   more than [size] connections. A failed connect releases the slot. *)
let take_conn ({ cfg; size; mutex; cond; _ } as pool) =
  let rec go () =
    Eio.Mutex.lock mutex;
    match pool.free with
    | connection :: rest ->
        pool.free <- rest;
        Eio.Mutex.unlock mutex;
        connection
    | [] ->
        if pool.created < size then begin
          pool.created <- pool.created + 1;
          Eio.Mutex.unlock mutex;
          match connect_one cfg with
          | connection -> connection
          | exception exn ->
              Eio.Mutex.lock mutex;
              pool.created <- pool.created - 1;
              Eio.Condition.broadcast cond;
              Eio.Mutex.unlock mutex;
              raise exn
        end
        else begin
          (* Eio re-locks the mutex before raising on cancellation, so
             the unlock must also run on the exceptional path. Otherwise
             one timed-out waiter permanently deadlocks the pool. *)
          match Eio.Condition.await cond mutex with
          | () ->
              Eio.Mutex.unlock mutex;
              go ()
          | exception exn ->
              Eio.Mutex.unlock mutex;
              raise exn
        end
  in
  go ()

(* The finally clause in with_pool runs under cancellation; protect the
   lock/update so a cancelled caller cannot leak a connection. *)
let release ({ mutex; cond; _ } as pool) connection =
  Eio.Cancel.protect (fun () ->
      Eio.Mutex.lock mutex;
      pool.free <- connection :: pool.free;
      Eio.Condition.broadcast cond;
      Eio.Mutex.unlock mutex)

let with_pool pool f =
  let connection = take_conn pool in
  Fun.protect ~finally:(fun () -> release pool connection) (fun () ->
      f connection)

let q ?params pool sql = with_pool pool (fun connection -> Pg.execute ?params connection sql)

let q_unit ?params pool sql =
  with_pool pool (fun connection -> Pg.execute_unit ?params connection sql)

let q_conn ?params connection sql = Pg.execute ?params connection sql

let q_conn_unit ?params connection sql = Pg.execute_unit ?params connection sql

(* The whole transaction is protected, including BEGIN and COMMIT, so a
   cancelled fiber never returns an open transaction to the pool. *)
let with_tx pool f =
  with_pool pool (fun connection ->
      let open_tx = ref false in
      Fun.protect
        ~finally:(fun () ->
          if !open_tx then
            try Pg.execute_unit connection "ROLLBACK" with _ -> ())
        (fun () ->
          Pg.execute_unit connection "BEGIN";
          open_tx := true;
          match f connection with
          | value ->
              Pg.execute_unit connection "COMMIT";
              open_tx := false;
              value
          | exception exn ->
              (try Pg.execute_unit connection "ROLLBACK" with _ -> ());
              open_tx := false;
              raise exn))

(* The tables the log chapter defines. Entity and tx are UUIDs; opaque
   content addresses are text; the one write truth is commits plus
   values. schema_refs is a derived name index (latest version per name).
   heads is the derived per-entity head index. *)
let bootstrap_sql =
  {|
CREATE TABLE IF NOT EXISTS midden_values (
  hash text PRIMARY KEY,
  bytes bytea NOT NULL,
  kind text NOT NULL CHECK (kind IN ('doc', 'schema', 'lens', 'program', 'blob'))
);

ALTER TABLE midden_values DROP CONSTRAINT IF EXISTS midden_values_kind_check;
ALTER TABLE midden_values ADD CONSTRAINT midden_values_kind_check
  CHECK (kind IN ('doc', 'schema', 'lens', 'program', 'blob'));

CREATE TABLE IF NOT EXISTS midden_commits (
  seq bigint PRIMARY KEY,
  entity uuid NOT NULL,
  prev text NULL,
  head text NULL REFERENCES midden_values(hash),
  schema text NULL REFERENCES midden_values(hash),
  author text NOT NULL,
  actor text NULL,
  reason text NULL,
  tx uuid NOT NULL,
  at timestamptz NOT NULL,
  chain text NOT NULL,
  namespace text NOT NULL DEFAULT 'local'
);

ALTER TABLE midden_commits ADD COLUMN IF NOT EXISTS namespace text NOT NULL DEFAULT 'local';
ALTER TABLE midden_commits DROP CONSTRAINT IF EXISTS midden_commits_chain_key;

CREATE UNIQUE INDEX IF NOT EXISTS midden_commits_ns_chain
  ON midden_commits (namespace, chain);

CREATE INDEX IF NOT EXISTS midden_commits_entity_seq
  ON midden_commits (entity, seq);

CREATE INDEX IF NOT EXISTS midden_commits_ns_entity_seq
  ON midden_commits (namespace, entity, seq);

CREATE TABLE IF NOT EXISTS midden_heads (
  namespace text NOT NULL DEFAULT 'local',
  entity uuid NOT NULL,
  head text NULL,
  schema text NULL,
  seq bigint NOT NULL,
  PRIMARY KEY (namespace, entity)
);

DO $$
BEGIN
  IF NOT EXISTS (
    SELECT 1 FROM information_schema.columns
    WHERE table_name = 'midden_heads' AND column_name = 'namespace'
  ) THEN
    ALTER TABLE midden_heads ADD COLUMN namespace text NOT NULL DEFAULT 'local';
    ALTER TABLE midden_heads DROP CONSTRAINT IF EXISTS midden_heads_pkey;
    ALTER TABLE midden_heads ADD PRIMARY KEY (namespace, entity);
  END IF;
END $$;

CREATE TABLE IF NOT EXISTS midden_schema_refs (
  name text PRIMARY KEY,
  hash text NOT NULL REFERENCES midden_values(hash),
  version integer NOT NULL
);

CREATE TABLE IF NOT EXISTS midden_schema_versions (
  name text NOT NULL,
  version integer NOT NULL,
  hash text NOT NULL REFERENCES midden_values(hash),
  PRIMARY KEY (name, version)
);

CREATE INDEX IF NOT EXISTS midden_schema_versions_hash
  ON midden_schema_versions (hash);

CREATE TABLE IF NOT EXISTS midden_projections (
  name text PRIMARY KEY,
  form_hash text NOT NULL,
  form_bytes bytea NOT NULL,
  schema_name text NOT NULL,
  schema_version integer NOT NULL,
  cursor_seq bigint NOT NULL DEFAULT 0
);

CREATE TABLE IF NOT EXISTS midden_cursors (
  name text PRIMARY KEY,
  after_seq bigint NOT NULL DEFAULT 0,
  schemas text[] NOT NULL DEFAULT '{}',
  updated_at timestamptz NOT NULL DEFAULT now()
);

CREATE TABLE IF NOT EXISTS midden_schema_migrations (
  name text PRIMARY KEY,
  applied_at timestamptz NOT NULL DEFAULT now()
);

INSERT INTO midden_schema_migrations (name) VALUES ('0001-init')
ON CONFLICT (name) DO NOTHING;

INSERT INTO midden_schema_migrations (name) VALUES ('0002-phase2')
ON CONFLICT (name) DO NOTHING;
|}

let bootstrap pool =
  let connection = take_conn pool in
  Fun.protect
    ~finally:(fun () -> release pool connection)
    (fun () -> ignore (Pg.simple_query connection bootstrap_sql))

let ping pool = with_pool pool (fun connection -> Pg.ping connection)

(* The clock spelling used in the commit row and in chain hashes. Seconds
   are enough for M1; seq, not time, orders commits. *)
let at_sql =
  "to_char(clock_timestamp() AT TIME ZONE 'UTC', \
   'YYYY-MM-DD\"T\"HH24:MI:SS\"Z\"')"
