(* Midden.Projection (spec.midden.borg.projections#projections/contract):
   the row operations a projection program returns, and their application,
   in memory.

   This module is the M1 cut: it holds derived rows and folds operations
   over them. The Postgres table, the program call and the cursor belong to
   the store; a step and its cursor advance are applied in one transaction
   there, so a table and its cursor never disagree here either.

   The representation of [t] is an implementation detail: callers build it
   with [empty] and change it with [apply]. [fold] returns rows sorted by
   key byte order, while each row keeps the pair order [Upsert] stored. *)

type meta = {
  seq : int;
  entity : string;
  author : string;
  actor : string option;
  reason : string option;
  tx : string;
  at : string;
}

(* The shape a program receives. This module neither builds nor validates
   it; it exists here so the contract has one spelling. *)
type step = {
  before : Csexp.t option;
  after : Csexp.t option;
  meta : meta;
}

type value =
  | Text of string
  | Int of int
  | Bool of bool
  | Null
  | Array of value list
  | Json of string

type row = (string * value) list

type op =
  | Upsert of string * row
  | Delete of string
  | Add of { key : string; column : string; delta : int }
  | Subtract of { key : string; column : string; delta : int }

module Table = Map.Make (String)

type t = row Table.t

type error =
  | Missing_row of string
  | Type_mismatch of { key : string; column : string }

let string_of_error = function
  | Missing_row key -> Printf.sprintf "missing row %S" key
  | Type_mismatch { key; column } ->
      Printf.sprintf "column %S of row %S does not hold an int" column key

let empty : t = Table.empty

let get (t : t) (key : string) = Table.find_opt key t

let fold (t : t) = Table.bindings t

(* A cell is the first pair carrying its name; a duplicate name in a row is
   not refused, and the first spelling wins. *)
let cell row column = List.assoc_opt column row

(* Change only the cell that was read: the first pair carrying the name. *)
let set_cell row column replacement =
  let rec go = function
    | [] -> []
    | (name, value) :: rest ->
        if String.equal name column then (name, replacement) :: rest
        else (name, value) :: go rest
  in
  go row

let adjust (t : t) ~key ~column ~f =
  match Table.find_opt key t with
  | None -> Error (Missing_row key)
  | Some row -> (
      match cell row column with
      | Some (Int n) ->
          Ok (Table.add key (set_cell row column (Int (f n))) t)
      | Some _ | None -> Error (Type_mismatch { key; column }))

let apply_op (t : t) = function
  | Upsert (key, row) -> Ok (Table.add key row t)
  | Delete key -> Ok (Table.remove key t)
  | Add { key; column; delta } -> adjust t ~key ~column ~f:(fun n -> n + delta)
  | Subtract { key; column; delta } ->
      adjust t ~key ~column ~f:(fun n -> n - delta)

let apply (t : t) (ops : op list) =
  let rec go (t : t) = function
    | [] -> Ok t
    | op :: rest -> (
        match apply_op t op with
        | Ok t -> go t rest
        | Error error -> Error error)
  in
  go t ops
