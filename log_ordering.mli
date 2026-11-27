(* Public interface for Midden.Log_ordering
   (spec.midden.borg.log#log/ordering). The sequence and head maps are
   private; append, commits and next_seq are the only observations. *)

type write = {
  entity : string;
  prev : string option;
  head : string option;
  schema : string option;
  author : string;
  actor : string option;
  reason : string option;
  tx : string;
  at : string;
  chain : string;
}

type t

type error = Conflict of string option

val empty : t

val append : t -> write -> (int * t, error) result

val commits : t -> (int * write) list

val next_seq : t -> int

val string_of_error : error -> string
