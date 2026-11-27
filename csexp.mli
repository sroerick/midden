(* Public interface for Midden.Csexp
   (spec.midden.borg.schema#schema/encoding/csexp). *)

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

val encode : t -> string

val decode : string -> (t, error) result

val string_of_error : error -> string
