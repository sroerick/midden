(lang dune 3.16)
(name midden)

(generate_opam_files true)

(package
 (name midden)
 (synopsis "Append-only content-addressed record store with schemas as values")
 (depends
  (ocaml (>= 5.0))
  (dune (>= 3.16))
  digestif
  eio
  cstruct
  pgx
  uuidm))
