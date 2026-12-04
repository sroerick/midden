# Midden

Append-only, content-addressed record store with schemas as values, in
OCaml/Postgres. Midden is the Postgres layer of the wyo stack (htmx,
Postgres, OCaml): an application can declare its data shape as an
s-expression value, write documents that cite that value by hash, and
evolve the shape by declaring a lens instead of running a migration.
Every structured table it reads is a projection: rebuildable from the
log, and swapped in rather than altered. The name is a packrat midden:
a desert archive that only grows.

The full design rationale lives in [midden.borg](midden.borg) and its inline
spec chapters under `borg/`:
[schema](borg/schema.borg), [log](borg/log.borg),
[projections](borg/projections.borg), [store](borg/store.borg),
[interface](borg/interface.borg), [claims](borg/claims.borg), and
[acceptance](borg/acceptance.borg). Values are the primitive, names are refs,
indexes are derived and must be rebuildable from truth, content rows
never update in place, and there is exactly ONE write truth: the log.

## Layout

- `midden.ml`: package entry point and re-exports.
- `csexp.ml` / `schema.ml` / `schema.mli`: canonical s-expression
  encoding and the schema form (atom types, fields, modifiers, schema
  lenses, error constructors).
- `record.ml` / `values.ml`: canonical records and the immutable value
  store (add/get/mem; content-addressed by hash).
- `log_commits.ml`, `log_ordering.ml`, `log_refs.ml`: the log. One
  global commit sequence for cursors plus per-entity hash chains for
  conflict detection; refs (heads) derived and rebuildable from the log.
- `borge_binding.ml`: schema pins against borge, hash drift checking.
- `projection.ml`, `default_views.ml`, `declarative.ml`: projections
  (replayable step/row values), default column plans, and the
  declarative projection surface.
- `personal.ml`, `as_of.ml`, `subscriptions.ml`, `read_your_writes.ml`,
  `health.ml`, `rebuild.ml`: personal-data handling, as-of/replay
  queries, cursors/acks, read-your-writes decisions, failure/health,
  and live-building rebuild/swap.
- `entity_id.ml`: deterministic UUIDv5-shaped entity identifiers
  (SHA-256 of `namespace || 0x00 || key`, RFC 4122 v5 bits).
- `verdict_kinds.ml`: verdict kinds and their inputs (well-formed,
  lens-total, lens-sampled, conforms, projection).
- `local/`: public `midden.local` sub-library (`local_store.ml`/`.mli`
  flat-file offline backend); `store/`: Postgres store (lib + tests);
  `test/`: per-module conformance tests; `scripts/`: dev/verify scripts.

Tests are black-box conformance suites under `midden/test/` and
top-level `*_conformance.ml` files, consuming the library through its
public operations only.

## Build

```sh
dune build --root=midden
```

## Test

```sh
dune runtest --root=midden --force
```

For a receipt-compatible gate including the Postgres store integration,
start the dedicated local Postgres cluster (`:5438`, database `midden`)
with `scripts/dev.sh` and run `scripts/verify.sh`:

```sh
bash midden/scripts/verify.sh          # pure conformance suites
bash midden/scripts/dev.sh start-pg    # initialize/start local Postgres on :5438
bash midden/scripts/verify.sh --store  # plus Postgres store integration
bash midden/scripts/dev.sh stop-pg     # stop cluster (use `clean` to delete it)
```

## License

See [LICENSE](LICENSE).
