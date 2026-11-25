let package_name = "midden"

(* Midden.Csexp (schema/encoding/csexp): the canonical encoder and decoder.

   One value type, two total operations:

     encode : t -> string
     decode : string -> (t, error) result

   [t] distinguishes atoms from lists and carries no inferred OCaml
   types; the schema layer decides what an atom means. Atoms are byte
   strings and list order is preserved, so encoding never reorders a
   list and never interprets a key or a number -- the schema layer owns
   canonical record order and refuses duplicate keys before it builds a
   value.

   The byte encoding is Rivest canonical s-expressions: an atom is its
   decimal length, a ':' and the bytes; a list is '(' elements ')'.
   Lengths carry no leading zeros. Decoding accepts exactly one byte
   string per value: there is no whitespace form, no trailing byte, no
   truncated atom, and no over-long length prefix. *)
module Csexp = struct
  type t = Atom of string | List of t list

  type error =
    | Empty_input
    | Unexpected_close_paren of int
    | Truncated_length_prefix of int
    | Invalid_length_prefix of int
    | Overlong_length_prefix of int
    | Truncated_atom of { offset : int; declared : int; available : int }
    | Unclosed_list of int
    | Trailing_bytes of int

  let string_of_error = function
    | Empty_input -> "empty input: expected exactly one csexp value"
    | Unexpected_close_paren offset ->
        Printf.sprintf "unexpected ')' at byte %d" offset
    | Truncated_length_prefix offset ->
        Printf.sprintf "truncated length prefix at byte %d" offset
    | Invalid_length_prefix offset ->
        Printf.sprintf "invalid length prefix at byte %d" offset
    | Overlong_length_prefix offset ->
        Printf.sprintf "over-long length prefix at byte %d" offset
    | Truncated_atom { offset; declared; available } ->
        Printf.sprintf "truncated atom at byte %d: declared %d byte(s), %d available"
          offset declared available
    | Unclosed_list offset -> Printf.sprintf "unclosed list opened at byte %d" offset
    | Trailing_bytes offset ->
        Printf.sprintf "trailing bytes at byte %d: expected exactly one value"
          offset

  let encode t =
    (* A list is emitted in the order it was built; atoms are written as
       their decimal byte length, ':' and their bytes. *)
    let buffer = Buffer.create 64 in
    let rec emit = function
      | Atom bytes ->
          Buffer.add_string buffer (string_of_int (String.length bytes));
          Buffer.add_char buffer ':';
          Buffer.add_string buffer bytes
      | List elements ->
          Buffer.add_char buffer '(';
          List.iter emit elements;
          Buffer.add_char buffer ')'
    in
    emit t;
    Buffer.contents buffer

  exception Parse_error of error

  let decode str =
    let len = String.length str in
    let fail error = raise (Parse_error error) in
    let is_digit c = c >= '0' && c <= '9' in
    (* Read a length prefix at [i] and return its value together with the
       index just past the ':'. Leading zeros, non-digits and values that
       cannot fit in the remaining input are refused here. *)
    let read_length i =
      if i >= len then fail (Truncated_length_prefix i);
      if not (is_digit str.[i]) then fail (Invalid_length_prefix i);
      let rec digits j acc first =
        if j < len && is_digit str.[j] then begin
          if first && str.[j] = '0' && j + 1 < len && is_digit str.[j + 1] then
            fail (Invalid_length_prefix i);
          let acc = (acc * 10) + (Char.code str.[j] - Char.code '0') in
          if acc > len - i then fail (Overlong_length_prefix i);
          digits (j + 1) acc false
        end
        else (j, acc)
      in
      let stop, value = digits i 0 true in
      if stop >= len then fail (Truncated_length_prefix i);
      if str.[stop] <> ':' then fail (Invalid_length_prefix i);
      (value, stop + 1)
    in
    let rec parse i =
      if i >= len then fail (Unclosed_list i);
      match str.[i] with
      | '(' ->
          let rec elements j acc =
            if j >= len then fail (Unclosed_list i);
            if str.[j] = ')' then (List (List.rev acc), j + 1)
            else
              let value, next = parse j in
              elements next (value :: acc)
          in
          elements (i + 1) []
      | ')' -> fail (Unexpected_close_paren i)
      | _ ->
          let declared, start = read_length i in
          if declared > len - start then
            fail (Truncated_atom { offset = i; declared; available = len - start });
          (Atom (String.sub str start declared), start + declared)
    in
    if len = 0 then Error Empty_input
    else
      match parse 0 with
      | value, next ->
          if next < len then Error (Trailing_bytes next) else Ok value
      | exception Parse_error error -> Error error
end

(* Midden.Record (schema/encoding/canonical-record): canonical records on
   top of [Csexp].

   A record is an association list of fields; each field is a key atom
   paired with one already-encoded value. [canonical] is the only record
   constructor: it sorts fields by the byte order of their keys and
   refuses a duplicate key with a structured error instead of silently
   choosing one of the values. The record is returned as a list of
   two-element lists, so the value goes through [Csexp.encode] unchanged
   apart from the ordering this function imposes.

   [integer] is the only integer constructor: canonical decimal, no
   leading zeros, and '-' only for a negative value. *)
module Record = struct
  type field = string * Csexp.t

  type error = Duplicate_key of string

  let string_of_error = function
    | Duplicate_key key -> Printf.sprintf "duplicate key %S" key

  (* Byte order of the key atoms: [String.compare] on OCaml strings is the
     lexicographic unsigned byte comparison, so equal keys end up
     adjacent and a single pass finds every duplicate. *)
  let compare_field (left, _) (right, _) = String.compare left right

  let canonical fields =
    let sorted = List.stable_sort compare_field fields in
    let rec first_duplicate = function
      | (left, _) :: ((right, _) :: _ as rest) ->
          if String.equal left right then Some left else first_duplicate rest
      | _ -> None
    in
    match first_duplicate sorted with
    | Some key -> Error (Duplicate_key key)
    | None ->
        Ok
          (Csexp.List
             (List.map
                (fun (key, value) -> Csexp.List [ Csexp.Atom key; value ])
                sorted))

  let integer value = Csexp.Atom (string_of_int value)
end
