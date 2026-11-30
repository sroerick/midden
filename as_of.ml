(* Midden.As_of (spec.midden.borg.projections#projections/as-of): the
   historical read, as an entity fold.

   [replay_through] keeps every pair not above [at_most], ascending by
   seq, and deduplicates nothing: the caller's slice of the log is the
   input, so an unsorted one is fine. [latest] is the value at the
   greatest qualifying seq, i.e. the last pair of that same order.

   seq is the only key either function sorts by, and the sort is stable,
   so a repeated seq is decided by input order alone: [replay_through]
   keeps each pair in input order among equals and [latest] takes the
   last of the group. A repeated seq is otherwise a caller error.

   Neither function reads the log or knows the store. The whole-table
   rebuild to a seq is the store's operation, not this module's. *)

let replay_through commits ~at_most =
  List.filter (fun (seq, _) -> seq <= at_most) commits
  |> List.stable_sort (fun (a, _) (b, _) -> Int.compare a b)

let latest commits ~at_most =
  let rec last acc = function
    | [] -> acc
    | (_, value) :: rest -> last (Some value) rest
  in
  last None (replay_through commits ~at_most)
