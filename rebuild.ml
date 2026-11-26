(* Midden.Rebuild
   (spec.midden.borg.projections#projections/rebuild-and-swap): the swap
   decision for a new table beside the live one.

   This module is the M1 cut: it records which abstract table is live, which
   is building and which was most recently replaced, and nothing else. The
   replay from seq 0, the Postgres transaction, the DDL and the join views
   belong to the store; a swap here is one value, so a reader sees either the
   old table or the new one and never a mix. The module does not replay
   commits, run a program, write DDL, recreate join views, or choose a grace
   window. It does not add a test file: a follow-up
   rebuild-and-swap-tests leaf owns the suite. *)

module Table = Map.Make (String)

type 'a t = {
  live : 'a Table.t;
  build : 'a Table.t;
  previous : 'a Table.t;
}

type error = Busy of string | No_build of string

let empty = { live = Table.empty; build = Table.empty; previous = Table.empty }

let string_of_error = function
  | Busy name -> Printf.sprintf "a build for %S is already in progress" name
  | No_build name -> Printf.sprintf "no build for %S" name

let live t name = Table.find_opt name t.live

let previous t name = Table.find_opt name t.previous

(* One build per name: a second begin_build before the swap is refused. *)
let begin_build t name table =
  match Table.find_opt name t.build with
  | Some _ -> Error (Busy name)
  | None -> Ok { t with build = Table.add name table t.build }

(* Repoint the stable name in one value and keep the replaced table as
   previous. A first build replaces nothing, so previous is left alone. *)
let swap t name =
  match Table.find_opt name t.build with
  | None -> Error (No_build name)
  | Some built -> (
      let previous =
        match Table.find_opt name t.live with
        | None -> t.previous
        | Some replaced -> Table.add name replaced t.previous
      in
      Ok
        {
          live = Table.add name built t.live;
          build = Table.remove name t.build;
          previous;
        })

(* Forget the replaced table; the live one is untouched. *)
let drop_previous t name = { t with previous = Table.remove name t.previous }
