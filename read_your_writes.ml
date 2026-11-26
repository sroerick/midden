(* Midden.Read_your_writes
   (spec.midden.borg.projections#projections/read-your-writes): the
   read-side decision for a lagging projection.

   A write returns the seq it committed at; a projection read passes
   [at_least] and asks whether the projection's [cursor] has reached it.
   The caller owns the waiting and the clock: this module does not sleep,
   query or own a timeout, and [timed_out] is the caller's answer to its
   own clock.

   The order below is the whole contract. A read the projection can never
   serve wins: when the projection is halted at [h] and [at_least] is [h]
   or later, [h] is the first commit it did not apply, so the read is
   [Unhealthy h]. Then a cursor at or past [at_least] is [Fresh], which
   includes an unhealthy projection asked for a seq it already applied
   (the table still serves as of last_good). Otherwise a read that has
   already timed out is [Stale], never fresh data presented as fresh.
   Otherwise [Wait], and the caller blocks and asks again.

   It does not read the log. *)

type state = Fresh | Wait | Stale | Unhealthy of int

let decide ~cursor ~at_least ~unhealthy ~timed_out =
  match unhealthy with
  | Some h when at_least >= h -> Unhealthy h
  | _ ->
    if cursor >= at_least then Fresh
    else if timed_out then Stale
    else Wait
