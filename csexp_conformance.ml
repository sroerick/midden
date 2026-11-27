(* Independent conformance suite for Midden.Csexp
   (schema/encoding/csexp-tests).

   This is a black-box test of the encoding decision in
   schema/encoding/csexp, not a test of the encoder's internals: every
   case goes through the public [encode] / [decode] pair and asserts the
   bytes on the wire. *)

open Midden

let failures = ref 0

let failf fmt =
  Printf.ksprintf
    (fun message ->
      incr failures;
      Printf.printf "csexp-conformance: FAIL %s\n" message)
    fmt

let show_bytes s = Printf.sprintf "%S" s

(* The canonical vectors: (value, exact canonical bytes). *)
let vectors =
  let open Csexp in
  [
    (* atoms *)
    (Atom "", "0:");
    (Atom "a", "1:a");
    (Atom "hello", "5:hello");
    (* an atom's bytes are not syntax: length prefix decides the boundary *)
    (Atom "a(b):2", "6:a(b):2");
    (Atom ")", "1:)");
    (* empty list *)
    (List [], "()");
    (* flat lists keep their order *)
    (List [ Atom "a"; Atom "b" ], "(1:a1:b)");
    (List [ Atom "b"; Atom "a" ], "(1:b1:a)");
    (* nested lists *)
    (List [ Atom "a"; List [ Atom "b"; Atom "c" ] ], "(1:a(1:b1:c))");
    (List [ List []; List [ Atom "" ] ], "(()(0:))");
    ( List
        [ Atom "record"; List [ Atom "k"; Atom "v" ]; List [ Atom "x"; List [] ] ],
      "(6:record(1:k1:v)(1:x()))" );
  ]

let check_vector (value, expected) =
  let actual = Csexp.encode value in
  if actual <> expected then
    failf "encode %s = %s, expected %s" "vector" (show_bytes actual)
      (show_bytes expected);
  match Csexp.decode actual with
  | Ok decoded when decoded = value -> ()
  | Ok decoded ->
      failf "decode(encode v) changed the value: re-encoded %s" (show_bytes
        (Csexp.encode decoded))
  | Error error ->
      failf "decode(encode v) refused canonical bytes %s: %s"
        (show_bytes actual) (Csexp.string_of_error error)

(* Stable bytes imply a stable hash: equal logical values map to equal
   byte strings and therefore to the same digest. *)
let check_determinism (value, _expected) =
  let first = Csexp.encode value in
  let second = Csexp.encode value in
  if first <> second then
    failf "encoding the same value twice produced different bytes";
  if Digest.string first <> Digest.string second then
    failf "the same logical value produced two different hashes";
  (* Re-encoding the decoded value must reproduce the same bytes. *)
  match Csexp.decode first with
  | Ok decoded ->
      let again = Csexp.encode decoded in
      if again <> first then
        failf "hash is not stable across a decode/encode cycle: %s vs %s"
          (show_bytes first) (show_bytes again);
      if Digest.string again <> Digest.string first then
        failf "decode/encode cycle changed the hash"
  | Error error ->
      failf "canonical bytes refused: %s" (Csexp.string_of_error error)

(* List order is part of the value: (a b) and (b a) are different. *)
let check_order () =
  let open Csexp in
  let ab = encode (List [ Atom "a"; Atom "b" ]) in
  let ba = encode (List [ Atom "b"; Atom "a" ]) in
  if ab = ba then failf "(a b) and (b a) encoded to the same bytes";
  if Digest.string ab = Digest.string ba then
    failf "(a b) and (b a) hashed the same";
  match (decode ab, decode ba) with
  | Ok x, Ok y ->
      if x = y then failf "(a b) and (b a) decoded to the same value";
      if encode x <> ab || encode y <> ba then
        failf "re-encoding did not round-trip (a b) / (b a)"
  | _ -> failf "(a b) or (b a) was refused by decode"

(* A non-canonical spelling is refused, never accepted as an equivalent
   value: no whitespace form, no trailing bytes, no truncated atom, no
   over-long length prefix, no implied list. *)
let non_canonical =
  [
    ("", "empty input");
    (" ", "whitespace instead of a length prefix");
    (" 1:a", "leading whitespace");
    ("1:a ", "trailing whitespace");
    ("(1:a )", "whitespace inside a list");
    ("1:a1:b", "trailing bytes after one value");
    ("()()", "two values");
    ("1:a)", "trailing close paren");
    (")", "unexpected close paren");
    ("1:a(", "trailing open paren");
    ("(1:a", "unclosed list");
    ("(", "unclosed empty list");
    ("2:a", "truncated atom");
    ("1:", "truncated atom of declared length one");
    ("5:ab", "truncated atom, declared longer than available");
    ("01:a", "leading zero in the length prefix");
    ("00:", "leading zero on the empty atom");
    ("1a", "length prefix without ':'");
    ("a:", "non-digit length prefix");
    (":a", "missing length prefix");
    ("-1:a", "signed length prefix");
    ("(:a)", "non-digit length prefix inside a list");
    ("99999999999999999999:a", "over-long length prefix");
  ]

let check_refused (input, why) =
  match Csexp.decode input with
  | Ok value ->
      failf "decode accepted a non-canonical %s (%s); it re-encodes to %s" why
        (show_bytes input) (show_bytes (Csexp.encode value))
  | Error _ -> ()

(* Nesting is limited by the heap, not the OCaml call stack: an untrusted
   input or a hand-built value must not turn totality into Stack_overflow. *)
let check_deep_nesting () =
  let depth = 100_000 in
  let value = ref (Csexp.Atom "x") in
  for _ = 1 to depth do
    value := Csexp.List [ !value ]
  done;
  let encoded = Csexp.encode !value in
  match Csexp.decode encoded with
  | Error error ->
      failf "a deeply nested canonical value was refused: %s"
        (Csexp.string_of_error error)
  | Ok decoded ->
      let again = Csexp.encode decoded in
      if again <> encoded then
        failf "a deeply nested value did not survive decode/encode"

let () =
  List.iter check_vector vectors;
  List.iter check_determinism vectors;
  check_order ();
  List.iter check_refused non_canonical;
  check_deep_nesting ();
  if !failures > 0 then begin
    Printf.printf "csexp-conformance: %d failure(s)\n" !failures;
    exit 1
  end;
  Printf.printf "csexp-conformance: ok (%d vectors, %d refused spellings)\n"
    (List.length vectors) (List.length non_canonical)
