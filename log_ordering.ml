(* Midden.Log_ordering (spec.midden.borg.log#log/ordering): the two
   orderings, each doing one job.

   PER-ENTITY CHAIN, for conflict detection. A write names the head it
   read ([prev]). [append] accepts it only when the entity's current head
   is [prev] ([None] on a create); otherwise it returns [Conflict] with
   the current head and leaves [t] untouched. Optimistic concurrency, no
   locks held across the caller's think time.

   GLOBAL SEQUENCE, for readers. [append] assigns the next seq starting at
   1, and [commits] returns the accepted writes in seq order, so a
   projection can fold the log from a cursor. [next_seq] is one past the
   last assigned seq.

   The module does not compute the chain, validate the write shape, or
   read or write Postgres. The single-transactor advisory lock and the
   durable seq are the store's job; this module is the in-memory decision
   those wrap. [tx] is carried so the store can group commits, but
   [append] does not enforce transaction atomicity: the store writes one
   tx as one transaction under the same lock. *)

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

module StringMap = Map.Make (String)

type t = {
  next : int;
  heads : string option StringMap.t;
  log : (int * write) list;
}

type error = Conflict of string option

let empty = { next = 1; heads = StringMap.empty; log = [] }

let string_of_error = function
  | Conflict None -> "conflict: current head is none"
  | Conflict (Some head) -> Printf.sprintf "conflict: current head is %S" head

(* A missing entity and an entity whose head is [None] have the same
   current head: [None]. [find_opt] would otherwise yield the nested
   [string option option]. *)
let current_head t entity =
  match StringMap.find_opt entity t.heads with
  | None -> None
  | Some head -> head

let append t write =
  let current = current_head t write.entity in
  if current <> write.prev then Error (Conflict current)
  else
    let seq = t.next in
    Ok
      ( seq,
        {
          next = seq + 1;
          heads = StringMap.add write.entity write.head t.heads;
          log = (seq, write) :: t.log;
        } )

(* [(seq, write)] pairs, ascending by seq: the order a reader's cursor
   walks. *)
let commits t = List.rev t.log

let next_seq t = t.next
