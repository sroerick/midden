(* Midden.Log_refs (spec.midden.borg.log#log/refs): entity heads are a
   derived index, not a second truth.

   heads (entity uuid PRIMARY KEY, head text NULL, schema text NULL, seq
   bigint): the transactor maintains it in the same transaction as the
   commit, because the conflict check reads it, and it stays derived --
   dropping it and folding commits by seq must rebuild it exactly. An
   index that cannot be rebuilt from the log is a second truth, and
   second truths are rejected.

   M1 cut: this module works over opaque hashes and is independent of
   log.commits' type. In M1 ordering and refs are independent modules
   with separate maps; the store projects one accepted write into both,
   and rebuild reproduces the refs index from the commits alone. The
   module does not read commits or the store, and adds no test file (a
   follow-up log.refs-tests leaf owns the black-box suite). *)

type head = {
  entity : string;
  head : string option;
  schema : string option;
  seq : int;
}

type error = Stale_seq of { entity : string; have : int; got : int }

module Table = Map.Make (String)

type t = head Table.t

let empty = Table.empty

(* Record the entity's head at seq. A seq that is not greater than the
   one already recorded for that entity is refused: heads only move
   forward. *)
let advance t h =
  match Table.find_opt h.entity t with
  | Some prev when h.seq <= prev.seq ->
    Error (Stale_seq { entity = h.entity; have = prev.seq; got = h.seq })
  | _ -> Ok (Table.add h.entity h t)

let find t entity = Table.find_opt entity t

(* Sorted by entity byte order; this is the observable equality. *)
let fold t = List.rev (Table.fold (fun _ h acc -> h :: acc) t [])

(* Sort the heads by seq and fold them in that order, refusing a
   duplicate seq for one entity exactly as advance does. *)
let rebuild hs =
  let sorted = List.stable_sort (fun a b -> compare a.seq b.seq) hs in
  List.fold_left
    (fun acc h ->
      match acc with
      | Error _ -> acc
      | Ok t -> advance t h)
    (Ok empty) sorted

let string_of_error = function
  | Stale_seq { entity; have; got } ->
    Printf.sprintf "stale seq for %s: have %d, got %d" entity have got
