(* Unit tests for Phase 2 pure/local additions: Midden.Entity_id and
   Midden_local.Local_store. *)

open Midden

let failures = ref 0

let failf fmt =
  Printf.ksprintf
    (fun msg ->
      incr failures;
      Printf.printf "phase2-conformance: FAIL %s\n" msg)
    fmt

let check label cond = if not cond then failf "%s" label

let rm_rf dir =
  let rec go path =
    if Sys.file_exists path then
      if Sys.is_directory path then begin
        Array.iter (fun name -> go (Filename.concat path name)) (Sys.readdir path);
        Unix.rmdir path
      end
      else Unix.unlink path
  in
  go dir

let check_entity_id () =
  let u1 = Entity_id.of_key ~namespace:"def" "foo/bar" in
  let u2 = Entity_id.of_key ~namespace:"def" "foo/bar" in
  let u3 = Entity_id.of_key ~namespace:"def" "foo/baz" in
  let u4 = Entity_id.of_key ~namespace:"route" "foo/bar" in
  check "entity_id not deterministic" (u1 = u2);
  check "entity_id collision on key" (u1 <> u3);
  check "entity_id collision on namespace" (u1 <> u4);
  check "entity_id length" (String.length u1 = 36);
  check "entity_id version 5 nibble" (u1.[14] = '5');
  check "entity_id RFC 4122 variant nibble"
    (u1.[19] = '8' || u1.[19] = '9' || u1.[19] = 'a' || u1.[19] = 'b')

let check_local_store () =
  let dir =
    Printf.sprintf "/tmp/midden-local-test-%d-%d" (Unix.getpid ())
      (int_of_float (Unix.gettimeofday () *. 1000.0))
  in
  Fun.protect
    ~finally:(fun () -> rm_rf dir)
    (fun () ->
      let st = Midden_local.Local_store.open_dir dir in
      let h1 = Midden_local.Local_store.put_blob st "hello-tpack" in
      check "has_blob true" (Midden_local.Local_store.has_blob st h1);
      check "get_blob roundtrip"
        (Midden_local.Local_store.get_blob st h1 = Some "hello-tpack");
      let atom s = Csexp.Atom s and form l = Csexp.List l in
      let def_schema =
        form
          [ atom "schema"; atom "def"; form [ atom "version"; atom "1" ];
            form
              [ atom "fields";
                form [ atom "hash"; atom ":string" ];
                form [ atom "name"; atom ":string" ];
                form [ atom "note"; atom ":string"; atom ":optional" ] ] ]
      in
      let sh =
        match Midden_local.Local_store.register_schema st def_schema with
        | Ok h -> h
        | Error e -> failf "register_schema: %s" e; ""
      in
      let eid = Entity_id.of_key ~namespace:"def" "id" in
      let doc1 =
        form [ form [ atom "hash"; atom h1 ]; form [ atom "name"; atom "id" ] ]
      in
      let c1 =
        match
          Midden_local.Local_store.put st ~entity:eid ~prev:None ~schema:sh
            ~author:"local" ~reason:"def:id" doc1
        with
        | Ok c -> c
        | Error e -> failf "put doc1: %s" e; exit 1
      in
      check "c1 seq = 1" (c1.seq = 1);
      (match Midden_local.Local_store.get st ~entity:eid with
      | Some { commit; document } ->
          check "get seq" (commit.seq = 1);
          check "get doc" (document = doc1)
      | None -> failf "get returned None");
      (* Conflict check *)
      (match
         Midden_local.Local_store.put st ~entity:eid ~prev:None ~schema:sh
           ~author:"local" doc1
       with
      | Error _ -> ()
      | Ok _ -> failf "stale prev accepted in local_store");
      (* Update with optional field present *)
      let doc2 =
        form
          [ form [ atom "hash"; atom h1 ]; form [ atom "name"; atom "id" ];
            form [ atom "note"; atom "identity" ] ]
      in
      let c2 =
        match
          Midden_local.Local_store.put st ~entity:eid ~prev:c1.head ~schema:sh
            ~author:"local" doc2
        with
        | Ok c -> c
        | Error e -> failf "put doc2: %s" e; exit 1
      in
      check "c2 seq = 2" (c2.seq = 2);
      (* Delete tombstone *)
      let c3 =
        match
          Midden_local.Local_store.delete st ~entity:eid ~prev:c2.head
            ~author:"local" ~reason:"rm" ()
        with
        | Ok c -> c
        | Error e -> failf "delete: %s" e; exit 1
      in
      check "c3 seq = 3" (c3.seq = 3);
      check "c3 tombstone head" (c3.head = None);
      check "get after delete is None"
        (Midden_local.Local_store.get st ~entity:eid = None);
      (* Reopen from disk and verify chain *)
      let st2 = Midden_local.Local_store.open_dir dir in
      let commits = Midden_local.Local_store.commits_with_prev st2 in
      check "reopen sees 3 commits" (List.length commits = 3);
      List.iter
        (fun ((c : Log_commits.t), prev_chain) ->
          let expected =
            Log_commits.chain_hash ~prev_chain ~entity:c.entity ~prev:c.prev
              ~head:c.head ~schema:c.schema ~author:c.author ~actor:c.actor
              ~reason:c.reason ~tx:c.tx ~at:c.at
          in
          check "reopen chain valid" (expected = c.chain))
        commits)

let () =
  check_entity_id ();
  check_local_store ();
  if !failures > 0 then begin
    Printf.printf "phase2-conformance: %d failure(s)\n" !failures;
    exit 1
  end;
  Printf.printf "phase2-conformance: ok\n"
