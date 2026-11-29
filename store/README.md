# midden store (M1 durable slice)

`Midden_store` is the Postgres layer over the pure `Midden` core. It uses
the stack's pure `pgx` over `Eio.Net`; it does not depend on tuna.

## Boot an isolated development database

```sh
midden/scripts/dev.sh start-pg
eval $(opam env --switch=poohstack --set-switch)
dune build --root=. midden
MIDDEN_TEST_PG=1 dune runtest --root=. midden/store --force
```

The development cluster listens on the socket directory `/tmp`, port
`5438`, database and user `midden`. It is deliberately separate from
tuna's clusters.

`MIDDEN_TEST_PG` is the suite's gate. Unset, the suite prints `SKIP` and
exits 0 so a machine without Postgres is never a red build. Set to
anything other than `1` (`true`, `TRUE`, empty), the gate is
misconfigured and the suite fails instead of reporting a vacuous green;
`MIDDEN_TEST_PG=1` runs every case against the cluster above.

Configuration:

| variable | default |
|---|---|
| `MIDDEN_DB_HOST` | `/tmp` |
| `MIDDEN_DB_PORT` | `5438` |
| `MIDDEN_DB_NAME` | `midden` |
| `MIDDEN_DB_USER` | `midden` |

`postgresql-contrib` is not needed: `gen_random_uuid()` is core in
PostgreSQL 13 and later.

## Surface

- `Store.connect` bootstraps the tables and opens a lazy connection pool.
- `Store.register_schema` stores the canonical schema value, registers its
  name, and creates its default view. A strictly newer version of the same
  name builds the view beside the live one, replays every live entity
  through the lens chain, and swaps the stable name in one transaction.
- `Store.put` validates the document, allocates the next global seq under
  one advisory transaction lock, appends a commit and value, updates the
  head index and default view, and commits all of it atomically.
- `Store.tx` writes a list of commits all-or-nothing. Every document is
  validated and every `prev` is checked before any row is written; the
  group shares one transaction UUID and one timestamp.
- `Store.get` returns the live document and attribution. `Store.get_as`
  lenses it forward to a requested schema version.
- `Store.history` returns the entity's commits newest first.
- `Store.heads` and `Store.head` expose the derived head index.
- `Store.rebuild_heads` deletes the head rows and recomputes them from
  commits.
- `Store.rebuild_schema_refs` deletes the name-to-latest-schema rows and
  recomputes them from the stored schema versions.
- `Store.rebuild_default_view` deletes and replays the default view for the
  schema named by the given hash, always at the currently registered
  version.

## Deliberate M1 limits

- `author` is a caller argument. The authenticated-session binding belongs
  to the interface layer and is not implemented.
- A schema version is never changed in place. A same-name, same-version
  registration with different bytes returns `Schema_conflict`; a newer
  version must name the registered version in its `from` clause.
- A new schema name cannot declare a `from` clause, because there is no
  previous version to evolve from.
- A schema name must fit PostgreSQL's 63-byte identifier limit and may not
  start with the reserved `midden_internal_` prefix.
- Default views support text, integers, booleans, timestamps, bytea, refs,
  and scalar lists. `:any` / `:list :any` map to jsonb, whose document
  representation is not defined; registration refuses rather than inventing
  one.
- An existing entity may move forward to a newer version of the same
  schema name, but not to another name and not backwards.
- Build and replaced default-view tables live under the reserved prefix:
  `midden_internal_build_<hash-of-name>` and
  `midden_internal_previous_<hash-of-name>`. The replaced table is dropped
  by the next swap. Join views over it are not recreated yet.
- An absent `:optional` field is canonical; it is stored as absent and
  projects as SQL `NULL`. `:list :ref` and `:any` are deferred to a later
  leaf.
- `:int` is PostgreSQL `bigint`, so document values must fit `int64`.
- Join views, backups/restore, personal-field encryption, and
  crypto-shredding are not part of this slice; the blob CAS, tombstones,
  durable declarative projections, subscription cursors with `NOTIFY`,
  and the `local` / `ns/<peer>` namespaces are.
