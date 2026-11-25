(* Package smoke test (interface/library/package-smoke).

   This is deliberately the smallest possible consumer of the midden
   library: it links against the package the way pp and tuna will and
   asserts the minimal entry point is there. Removing or renaming
   [Midden.package_name] stops this file compiling, so the check fails
   by construction rather than by assertion message. *)

let () =
  let name = Midden.package_name in
  if name = "" then failwith "midden: package entry point is empty";
  if name <> "midden" then
    failwith (Printf.sprintf "midden: package entry point is %S, expected \"midden\"" name);
  print_endline "package-smoke: ok (midden.package_name = \"midden\")"
