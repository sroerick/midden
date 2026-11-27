(* Public interface for Midden.Read_your_writes
   (spec.midden.borg.projections#projections/read-your-writes). *)

type state = Fresh | Wait | Stale | Unhealthy of int

val decide :
  cursor:int ->
  at_least:int ->
  unhealthy:int option ->
  timed_out:bool ->
  state
