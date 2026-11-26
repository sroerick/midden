(* Midden.Health (spec.midden.borg.projections#projections/failure): the
   halt decision for one projection.

   [healthy 0] is the empty projection: nothing applied yet, and seq
   starts at 1 (log/ordering). [Healthy n] means every commit through seq
   [n] has been applied. [fail] on a [Healthy n] pins [Unhealthy] at the
   failing seq with the entity and the error, so [last_good] is then
   [seq - 1]: the table serves as of the last commit it did apply. A fail
   whose seq is not greater than the healthy cursor is ignored, because
   nothing was applied at or below it and [last_good] must not move
   backwards. [fail] on an [Unhealthy] value returns it unchanged: the
   first failure is the halt point, and there is no skip operator. The seq
   carried by [Unhealthy] is the commit that could not be applied, never a
   later one.

   The module does not read the log, run a program, make a table
   unavailable, or recover: recovery is a new version built by
   rebuild-and-swap, and the read side consults this state through
   read-your-writes. [string_of] is a diagnostic for logs, not a parse
   format. *)

type t =
  | Healthy of int
  | Unhealthy of { seq : int; entity : string; error : string }

let healthy seq = Healthy seq

let fail t ~seq ~entity ~error =
  match t with
  | Healthy n when seq <= n -> Healthy n
  | Healthy _ -> Unhealthy { seq; entity; error }
  | Unhealthy _ -> t

let last_good = function Healthy n -> n | Unhealthy { seq; _ } -> seq - 1

let is_healthy = function Healthy _ -> true | Unhealthy _ -> false

let string_of = function
  | Healthy n -> Printf.sprintf "healthy through seq %d" n
  | Unhealthy { seq; entity; error } ->
      Printf.sprintf "unhealthy at seq %d for %s: %s" seq entity error
