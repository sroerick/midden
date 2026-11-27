(* Public interface for Midden.Log_commits
   (spec.midden.borg.log#log/commits). *)

type t = {
  seq : int;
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

type error = Malformed of string | Bad_chain of string

val chain_hash :
  prev_chain:string option ->
  entity:string ->
  prev:string option ->
  head:string option ->
  schema:string option ->
  author:string ->
  actor:string option ->
  reason:string option ->
  tx:string ->
  at:string ->
  string

val to_record : t -> Csexp.t

val of_record :
  prev_chain:string option -> Csexp.t -> (t, error) result

val string_of_error : error -> string
