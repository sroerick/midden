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
