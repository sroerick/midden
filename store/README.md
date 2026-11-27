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
  name, and creates its default view.
- `Store.put` validates the document, allocates the next global seq under
  one advisory transaction lock, appends a commit and value, updates the
  head index and default view, and commits all of it atomically.
- `Store.get` returns the live document and attribution.
- `Store.history` returns the entity's commits newest first.
- `Store.heads` and `Store.head` expose the derived head index.
- `Store.rebuild_heads` deletes the head rows and recomputes them from
  commits.
- `Store.rebuild_default_view` deletes and replays one default view from
  live heads through the same projection code.

## Deliberate M1 limits

- `author` is a caller argument. The authenticated-session binding belongs
  to the interface layer and is not implemented.
- One schema version per name. A same-name replacement returns
  `Schema_conflict`; it needs rebuild-and-swap, which is not in this slice.
- Default views support text, integers, booleans, timestamps, bytea, refs,
  and scalar lists. `:any` / `:list :any` map to jsonb, whose document
  representation is not defined; registration refuses rather than inventing
  one.
- `Store.put` writes one commit. The `tx [...] -> all or nothing` operation
  is not exposed yet.
- A single put may not move an existing entity to a different schema.
- `:optional` fields must still be present in a document; the book does not
  yet define an absent-field or SQL-NULL document spelling.
- `:int` is PostgreSQL `bigint`, so document values must fit `int64`.
- Projection execution, declarative forms, join views, subscriptions,
  tombstone writes, backup/restore, encryption, and crypto-shredding are not
  part of this slice.
