(* Independent conformance suite for Midden.Values
   (spec.midden.borg.log#log/values-tests).

   Like package-smoke and the encoding conformance suites this is
   black-box: every case goes through the public [Values.add] / [Values.get]
   / [Values.mem] / [Values.kind_of_string] / [Values.string_of_kind] pair
   only. The addresses it expects are the published sha256 digests of the
   exact literal bytes, so the suite fails if the hashing or the hex
   rendering drifts. *)

open Midden

let failures = ref 0

let failf fmt =
  Printf.ksprintf
    (fun message ->
      incr failures;
      Printf.printf "values-conformance: FAIL %s\n" message)
    fmt

let bytes s = Bytes.of_string s
let string b = Bytes.to_string b

(* Published sha256 digests (lowercase hex) of the literal bytes. *)
let sha256_empty = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
let sha256_abc = "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"

let check_hex_shape label address =
  if String.length address <> 64 then
    failf "%s: address %S is not 64 hex characters" label address
  else
    String.iter
      (fun c ->
        if not ((c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) then
          failf "%s: address %S is not lowercase hex" label address)
      address

(* add returns the sha256 of the exact bytes, and the same bytes twice keep
   one address. *)
let check_add_addresses () =
  let address, store = Values.add Values.empty Values.Doc (bytes "") in
  check_hex_shape "empty bytes" address;
  if address <> sha256_empty then
    failf "add of empty bytes returned %S, expected %S" address sha256_empty;
  if not (Values.mem store address) then
    failf "empty bytes are not present after add";
  let address, store = Values.add store Values.Doc (bytes "abc") in
  if address <> sha256_abc then
    failf "add of \"abc\" returned %S, expected %S" address sha256_abc;
  (* Adding the same bytes again returns the same address. *)
  let again, _store = Values.add store Values.Doc (bytes "abc") in
  if again <> address then
    failf "re-adding \"abc\" returned %S, expected %S" again address

(* Different bytes get different addresses. *)
let check_distinct_bytes () =
  let a, _ = Values.add Values.empty Values.Doc (bytes "one") in
  let b, _ = Values.add Values.empty Values.Doc (bytes "two") in
  if a = b then failf "different bytes share the address %S" a

(* get returns the stored kind and bytes; mem is true only for a present
   address. *)
let check_get_and_mem () =
  let address, store = Values.add Values.empty Values.Program (bytes "card") in
  (match Values.get store address with
  | None -> failf "get of a present address returned None"
  | Some (kind, stored) ->
      if kind <> Values.Program then
        failf "get returned the wrong kind for a program value";
      if string stored <> "card" then
        failf "get returned bytes %S, expected \"card\"" (string stored));
  if not (Values.mem store address) then
    failf "mem is false for a present address";
  if Values.mem store sha256_abc then
    failf "mem is true for an absent address";
  match Values.get store sha256_abc with
  | None -> ()
  | Some _ -> failf "get of an absent address returned a value"

(* Adding the same bytes under a different kind is a no-op: the first kind
   and the original bytes remain, and the store is unchanged. *)
let check_first_kind_wins () =
  let original = bytes "shared" in
  let address, store = Values.add Values.empty Values.Doc original in
  let before = store in
  let again, store = Values.add store Values.Lens (bytes "shared") in
  if again <> address then
    failf "duplicate add under another kind returned %S, expected %S" again
      address;
  if store <> before then
    failf "duplicate add under another kind changed the store";
  match Values.get store address with
  | None -> failf "duplicate add dropped the stored value"
  | Some (kind, stored) ->
      if kind <> Values.Doc then failf "duplicate add changed the kind";
      if string stored <> "shared" then
        failf "duplicate add changed the bytes to %S" (string stored)

(* A duplicate add leaves the store unchanged, kind and bytes alike. *)
let check_duplicate_leaves_store_unchanged () =
  let _, store = Values.add Values.empty Values.Schema (bytes "same") in
  let before = store in
  let _, store = Values.add store Values.Schema (bytes "same") in
  if store <> before then failf "duplicate add changed the store"

(* A caller that mutates either the input buffer or a buffer returned by
   get must not change the stored value under an existing address. *)
let check_immutable_bytes () =
  let original = bytes "fixed" in
  let address, store = Values.add Values.empty Values.Doc original in
  Bytes.set original 0 'X';
  (match Values.get store address with
  | None -> failf "the stored value disappeared after mutating the input"
  | Some (_, stored) ->
      if string stored <> "fixed" then
        failf "mutating the input changed the stored bytes to %S" (string stored));
  (match Values.get store address with
  | None -> failf "the stored value disappeared on a second get"
  | Some (_, returned) -> Bytes.set returned 0 'Y');
  match Values.get store address with
  | None -> failf "the stored value disappeared after mutating a returned buffer"
  | Some (_, stored) ->
      if string stored <> "fixed" then
        failf "mutating a returned buffer changed the stored bytes to %S"
          (string stored)

(* kind_of_string accepts exactly doc, schema, lens and program; the
   spelling round-trips through string_of_kind. *)
let check_kinds () =
  List.iter
    (fun spelling ->
      match Values.kind_of_string spelling with
      | None -> failf "kind_of_string refused %S" spelling
      | Some kind ->
          if Values.string_of_kind kind <> spelling then
            failf "string_of_kind did not round-trip %S (got %S)" spelling
              (Values.string_of_kind kind))
    [ "doc"; "schema"; "lens"; "program" ];
  List.iter
    (fun spelling ->
      match Values.kind_of_string spelling with
      | None -> ()
      | Some kind ->
          failf "kind_of_string accepted %S as %S" spelling
            (Values.string_of_kind kind))
    [ "Doc"; "DOC"; ""; "doc "; "docs"; "record"; "lenses"; "programm" ]

let () =
  check_add_addresses ();
  check_distinct_bytes ();
  check_get_and_mem ();
  check_first_kind_wins ();
  check_duplicate_leaves_store_unchanged ();
  check_immutable_bytes ();
  check_kinds ();
  if !failures > 0 then begin
    Printf.printf "values-conformance: %d failure(s)\n" !failures;
    exit 1
  end;
  Printf.printf "values-conformance: ok\n"
