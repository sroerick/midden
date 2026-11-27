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
     their decimal byte length, ':' and their bytes. The work list makes
     nesting depth use heap rather than the OCaml call stack, so encode
     stays total for a deeply nested hand-built value. *)
  let buffer = Buffer.create 64 in
  let rec emit = function
    | [] -> ()
    | `Atom bytes :: rest ->
        Buffer.add_string buffer (string_of_int (String.length bytes));
        Buffer.add_char buffer ':';
        Buffer.add_string buffer bytes;
        emit rest
    | `List elements :: rest ->
        Buffer.add_char buffer '(';
        emit
          (List.rev_append
             (List.rev_map (fun value -> `Value value) elements)
             (`Close :: rest))
    | `Value (Atom bytes) :: rest -> emit (`Atom bytes :: rest)
    | `Value (List elements) :: rest -> emit (`List elements :: rest)
    | `Close :: rest ->
        Buffer.add_char buffer ')';
        emit rest
  in
  emit [ `Value t ];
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
  (* Frames are the open lists, innermost first, each with its opening
     offset and its elements in reverse. This is an explicit stack: the
     parser does not consume the OCaml call stack for nesting depth. *)
  let rec parse i frames =
    if i >= len then
      match frames with
      | (start, _) :: _ -> fail (Unclosed_list start)
      | [] -> fail (Unclosed_list i)
    else
      match str.[i] with
      | '(' -> parse (i + 1) ((i, []) :: frames)
      | ')' -> (
          match frames with
          | [] -> fail (Unexpected_close_paren i)
          | (_, elements) :: parent ->
              let value = List (List.rev elements) in
              let next = i + 1 in
              (match parent with
              | [] ->
                  if next < len then Error (Trailing_bytes next) else Ok value
              | (start, values) :: rest ->
                  parse next ((start, value :: values) :: rest)))
      | _ ->
          let declared, start = read_length i in
          if declared > len - start then
            fail
              (Truncated_atom
                 { offset = i; declared; available = len - start });
          let value = Atom (String.sub str start declared) in
          let next = start + declared in
          (match frames with
          | [] ->
              if next < len then Error (Trailing_bytes next) else Ok value
          | (opened, values) :: rest ->
              parse next ((opened, value :: values) :: rest))
  in
  if len = 0 then Error Empty_input
  else match parse 0 [] with
    | result -> result
    | exception Parse_error error -> Error error
