(* Midden.Subscriptions
   (spec.midden.borg.projections#projections/subscriptions): the cursor
   decision, in memory.

   A subscriber is a named cursor plus a filter (schema names). [pending]
   is a filter over what the caller supplies, not a read: the module does
   not touch the log, deliver a notification, or persist a cursor. A
   missed NOTIFY costs latency because the cursor is the truth.

   Acknowledgement only moves forward: [ack] refuses an unknown name and a
   seq at or below the recorded [after], so a cursor never rewinds. *)

module Cursors = Map.Make (String)

type cursor = { name : string; after : int; schemas : string list }

type t = cursor Cursors.t

type error =
  | Duplicate_cursor of string
  | Unknown_cursor of string
  | Stale_ack of { name : string; have : int; got : int }

let empty = Cursors.empty

let subscribe t ~name ~after ~schemas =
  if Cursors.mem name t then Error (Duplicate_cursor name)
  else Ok (Cursors.add name { name; after; schemas } t)

let pending t ~name commits =
  match Cursors.find_opt name t with
  | None -> []
  | Some cursor ->
      let selected =
        List.filter
          (fun (seq, schema, _) ->
            seq > cursor.after
            &&
            match cursor.schemas with
            | [] -> true
            | schemas -> List.mem schema schemas)
          commits
      in
      List.stable_sort (fun (a, _, _) (b, _, _) -> Int.compare a b) selected

let ack t ~name ~seq =
  match Cursors.find_opt name t with
  | None -> Error (Unknown_cursor name)
  | Some cursor ->
      if seq <= cursor.after then
        Error (Stale_ack { name; have = cursor.after; got = seq })
      else Ok (Cursors.add name { cursor with after = seq } t)

let cursor_of t name = Cursors.find_opt name t
