(* Independent conformance suite for Midden.Record
   (schema/encoding/canonical-record-tests).

   Like csexp-conformance this is black-box: every case goes through
   [Record.canonical] / [Record.integer] and then through the public
   [Csexp.encode] / [Csexp.decode] pair, asserting the bytes on the wire.
   It does not read the record encoder's internals. *)

open Midden

let failures = ref 0

let failf fmt =
  Printf.ksprintf
    (fun message ->
      incr failures;
      Printf.printf "record-conformance: FAIL %s\n" message)
    fmt

let show_bytes s = Printf.sprintf "%S" s

let encode_record fields =
  match Record.canonical fields with
  | Ok record -> Ok (Csexp.encode record)
  | Error error -> Error error

(* Fields supplied out of order encode in byte-sorted key order. *)
let check_sorted_order () =
  let open Csexp in
  match
    encode_record
      [ ("b", Atom "2"); ("c", Atom "3"); ("a", Atom "1") ]
  with
  | Error error ->
      failf "canonical refused an out-of-order record: %s"
        (Record.string_of_error error)
  | Ok bytes ->
      let expected = "((1:a1:1)(1:b1:2)(1:c1:3))" in
      if bytes <> expected then
        failf "out-of-order fields encoded %s, expected %s"
          (show_bytes bytes) (show_bytes expected);
      (* the keys really are in byte order, not insertion order *)
      let keys =
        [ "c"; "a"; "b" ]
        |> List.map (fun key -> (key, Atom key))
        |> encode_record
      in
      (match keys with
      | Ok other when other <> bytes ->
          (* different value set (key = value), so only check the prefixes *)
          let prefix = "((1:a1:a)" in
          let start = String.length prefix in
          if String.length other < start then
            failf "sorted record %s is too short to inspect"
              (show_bytes other)
          else if String.sub other 0 start <> prefix then
            failf "sorted record %s does not start with %s"
              (show_bytes other) (show_bytes prefix)
      | Ok _ -> ()
      | Error error ->
          failf "canonical refused a record keyed by atoms: %s"
            (Record.string_of_error error))

(* The same fields in different input orders produce identical bytes and
   therefore the same hash. *)
let check_order_independence () =
  let open Csexp in
  let fields = [ ("b", Atom "2"); ("a", Atom "1"); ("c", Atom "3") ] in
  let permutations =
    [
      [ ("a", Atom "1"); ("b", Atom "2"); ("c", Atom "3") ];
      [ ("c", Atom "3"); ("b", Atom "2"); ("a", Atom "1") ];
      [ ("b", Atom "2"); ("c", Atom "3"); ("a", Atom "1") ];
    ]
  in
  let reference =
    match encode_record fields with
    | Ok bytes -> bytes
    | Error error ->
        failf "canonical refused the reference record: %s"
          (Record.string_of_error error);
        ""
  in
  List.iter
    (fun permutation ->
      match encode_record permutation with
      | Error error ->
          failf "canonical refused a permutation: %s"
            (Record.string_of_error error)
      | Ok bytes ->
          if bytes <> reference then
            failf "permutation encoded %s, expected %s" (show_bytes bytes)
              (show_bytes reference);
          if Digest.string bytes <> Digest.string reference then
            failf "a permutation hashed differently from the reference")
    permutations

(* A duplicate key is refused rather than silently overwritten, and the
   error names that key. *)
let check_duplicate_refused () =
  let open Csexp in
  let cases =
    [
      ([ ("a", Atom "1"); ("a", Atom "2") ], "a");
      ([ ("b", Atom "2"); ("a", Atom "1"); ("b", Atom "3") ], "b");
      ([ ("k", List []); ("j", Atom "x"); ("k", Atom "y") ], "k");
    ]
  in
  List.iter
    (fun (fields, key) ->
      match Record.canonical fields with
      | Ok record ->
          failf "canonical accepted duplicate key %S; it encoded %s" key
            (show_bytes (Csexp.encode record))
      | Error (Record.Duplicate_key named) ->
          if not (String.equal named key) then
            failf "duplicate error named %S, expected %S" named key)
    cases

(* [integer] emits canonical decimal: no leading zero, no '+', '-' only
   for a negative value. *)
let check_integer () =
  (* the atom is the decimal spelling, so its length prefix is part of the
     canonical bytes: 0 is the byte "1:0", never a zero-length atom *)
  let cases = [ (0, "1:0"); (42, "2:42"); (-7, "2:-7") ] in
  List.iter
    (fun (value, expected) ->
      let actual = Csexp.encode (Record.integer value) in
      if actual <> expected then
        failf "integer %d encoded %s, expected %s" value (show_bytes actual)
          (show_bytes expected);
      (* no '+', no leading zero, no double '-' *)
      if String.contains actual '+' then
        failf "integer %d encoded with a '+'" value;
      let colon = String.index actual ':' in
      let body =
        String.sub actual (colon + 1) (String.length actual - colon - 1)
      in
      let digits =
        if String.length body > 0 && body.[0] = '-' then
          String.sub body 1 (String.length body - 1)
        else body
      in
      if String.length digits = 0 then
        failf "integer %d encoded an empty decimal spelling" value;
      if String.length digits > 1 && digits.[0] = '0' then
        failf "integer %d encoded with a leading zero" value;
      match Csexp.decode actual with
      | Ok (Csexp.Atom body_again) when body_again = body -> ()
      | Ok (Csexp.Atom _) ->
          failf "integer %d decoded to different bytes" value
      | Ok _ -> failf "integer %d decoded to a list" value
      | Error error ->
          failf "integer %d was refused by decode: %s" value
            (Csexp.string_of_error error))
    cases;
  (* no '+' and no leading zero on zero itself *)
  let zero = Csexp.encode (Record.integer 0) in
  if zero <> "1:0" then failf "zero encoded %s" (show_bytes zero)

(* Nested Csexp.t values survive a record encode/decode round trip
   unchanged. *)
let check_nested_round_trip () =
  let open Csexp in
  let nested =
    List
      [
        Atom "outer";
        List [ Atom "k"; List [ Atom ""; Atom "(a):2" ] ];
        List [];
        List [ List [ Atom "deep"; List [ Atom "x" ] ] ];
      ]
  in
  let fields =
    [ ("z", nested); ("a", Atom "plain"); ("m", List [ nested; nested ]) ]
  in
  match encode_record fields with
  | Error error ->
      failf "canonical refused nested values: %s" (Record.string_of_error error)
  | Ok bytes -> (
      (* the decoded record re-encodes to the same bytes *)
      match Csexp.decode bytes with
      | Error error ->
          failf "decode refused canonical record bytes %s: %s"
            (show_bytes bytes) (Csexp.string_of_error error)
      | Ok value ->
              if Csexp.encode value <> bytes then
                failf "record bytes %s did not re-encode identically"
                  (show_bytes bytes);
              (* pull the nested value back out and compare it directly *)
              let field_value key =
                let rec find = function
                  | [] -> None
                  | List [ Atom k; v ] :: rest ->
                      if String.equal k key then Some v else find rest
                  | _ :: rest -> find rest
                in
                match value with List fields -> find fields | _ -> None
              in
              (match field_value "z" with
              | Some got when got = nested -> ()
              | Some got ->
                  failf "nested value round-tripped to %s"
                    (show_bytes (Csexp.encode got))
              | None -> failf "nested field z is missing from the decoded record"))

(* The pinned vector: (b, Atom "2") and (a, Atom "1") encode as
   ((1:a1:1)(1:b1:2)). *)
let check_pinned_vector () =
  let open Csexp in
  match encode_record [ ("b", Atom "2"); ("a", Atom "1") ] with
  | Error error ->
      failf "canonical refused the pinned vector: %s"
        (Record.string_of_error error)
  | Ok bytes ->
      let expected = "((1:a1:1)(1:b1:2))" in
      if bytes <> expected then
        failf "pinned vector encoded %s, expected %s" (show_bytes bytes)
          (show_bytes expected)

let () =
  check_sorted_order ();
  check_order_independence ();
  check_duplicate_refused ();
  check_integer ();
  check_nested_round_trip ();
  check_pinned_vector ();
  if !failures > 0 then begin
    Printf.printf "record-conformance: %d failure(s)\n" !failures;
    exit 1
  end;
  Printf.printf
    "record-conformance: ok (ordering, determinism, duplicates, integers, \
     nesting)\n"
