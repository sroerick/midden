(* Flat-file Midden backend: <dir>/{values/<sha256>, commits.csexp, lock}. *)

open Midden

type t = { root : string }

type stored = {
  commit : Log_commits.t;
  document : Csexp.t;
}

let ( / ) = Filename.concat

let rec mkdir_p path =
  if path = "" || path = "/" || Sys.file_exists path then ()
  else begin
    mkdir_p (Filename.dirname path);
    try Unix.mkdir path 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
  end

let sha256 s = Digestif.SHA256.(to_hex (digest_string s))

let is_hex64 s =
  String.length s = 64
  && String.for_all (fun c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) s

let read_file path =
  let ic = open_in_bin path in
  Fun.protect ~finally:(fun () -> close_in ic) (fun () ->
      really_input_string ic (in_channel_length ic))

let write_atomic path data =
  let tmp = Printf.sprintf "%s.tmp.%d" path (Unix.getpid ()) in
  let fd = Unix.openfile tmp [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644 in
  Fun.protect ~finally:(fun () -> Unix.close fd) (fun () ->
      let len = String.length data in
      let rec go off =
        if off < len then
          let n = Unix.write_substring fd data off (len - off) in
          go (off + n)
      in
      go 0;
      Unix.fsync fd);
  Unix.rename tmp path

let open_dir dir =
  mkdir_p (dir / "values");
  { root = dir }

let root t = t.root

let with_lock t f =
  mkdir_p t.root;
  let fd = Unix.openfile (t.root / "lock") [ Unix.O_RDWR; Unix.O_CREAT ] 0o644 in
  Fun.protect
    ~finally:(fun () ->
      (try Unix.lockf fd Unix.F_ULOCK 0 with _ -> ());
      Unix.close fd)
    (fun () ->
      Unix.lockf fd Unix.F_LOCK 0;
      f ())

let put_blob t bytes =
  let h = sha256 bytes in
  let p = t.root / "values" / h in
  if not (Sys.file_exists p) then write_atomic p bytes;
  h

let get_blob t hash =
  if not (is_hex64 hash) then None
  else
    let p = t.root / "values" / hash in
    if Sys.file_exists p then Some (read_file p) else None

let has_blob t hash = is_hex64 hash && Sys.file_exists (t.root / "values" / hash)

let register_schema t form =
  match Schema.of_csexp form with
  | Error e -> Error (Schema.string_of_error e)
  | Ok s ->
      let bytes = Csexp.encode (Schema.to_csexp s) in
      Ok (put_blob t bytes)

let schema_by_hash t hash =
  match get_blob t hash with
  | None -> None
  | Some bytes -> (
      match Csexp.decode bytes with
      | Error _ -> None
      | Ok form -> (
          match Schema.of_csexp form with Ok s -> Some s | Error _ -> None))

(* commits.csexp stores one "<decimal-len>:" followed by exact csexp bytes
   followed by "\n" per commit. A torn final fragment (no complete record)
   is ignored and truncated on the next append; a corrupt committed record
   (complete line that fails parsing or hash-chain checks) raises Failure. *)
let read_commits_unlocked t =
  let path = t.root / "commits.csexp" in
  if not (Sys.file_exists path) then ([], 0)
  else
    let data = read_file path in
    let len = String.length data in
    let rec go pos prev_chain acc =
      if pos >= len then (List.rev acc, pos)
      else
        let has_nl = String.index_from_opt data pos '\n' <> None in
        match String.index_from_opt data pos ':' with
        | None ->
            if has_nl then failwith "commits.csexp: corrupt committed line (missing length)"
            else (List.rev acc, pos)
        | Some colon -> (
            match int_of_string_opt (String.sub data pos (colon - pos)) with
            | None ->
                if has_nl then failwith "commits.csexp: corrupt committed line (bad length)"
                else (List.rev acc, pos)
            | Some n when n < 0 ->
                failwith "commits.csexp: negative record length"
            | Some n when colon + 1 + n >= len ->
                (* incomplete trailing record — crash mid-write *)
                (List.rev acc, pos)
            | Some n ->
                let payload = String.sub data (colon + 1) n in
                let nl = colon + 1 + n in
                if data.[nl] <> '\n' then
                  failwith "commits.csexp: missing trailing newline after record"
                else
                  match Csexp.decode payload with
                  | Error _ -> failwith "commits.csexp: invalid csexp in committed record"
                  | Ok rec_csexp -> (
                      match Log_commits.of_record ~prev_chain rec_csexp with
                      | Error e ->
                          failwith
                            ("commits.csexp: invalid commit chain: "
                            ^ Log_commits.string_of_error e)
                      | Ok c ->
                          go (nl + 1) (Some c.Log_commits.chain)
                            ((c, prev_chain) :: acc)))
    in
    go 0 None []

let commits_with_prev t = fst (read_commits_unlocked t)
let commits t = List.map fst (commits_with_prev t)

let rebuild_refs rows =
  let heads =
    List.map
      (fun (c : Log_commits.t) ->
        {
          Log_refs.entity = c.entity;
          head = c.head;
          schema = c.schema;
          seq = c.seq;
        })
      rows
  in
  match Log_refs.rebuild heads with
  | Ok r -> r
  | Error e -> failwith (Log_refs.string_of_error e)

let now_iso () =
  let tm = Unix.gmtime (Unix.gettimeofday ()) in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02dZ" (tm.tm_year + 1900)
    (tm.tm_mon + 1) tm.tm_mday tm.tm_hour tm.tm_min tm.tm_sec

let fresh_uuid () =
  let ic = open_in_bin "/dev/urandom" in
  let raw = Fun.protect ~finally:(fun () -> close_in ic) (fun () -> really_input_string ic 16) in
  Entity_id.of_key ~namespace:"midden-local-tx" raw

let append_commit_unlocked t ~entity ~prev ~head ~schema ~author ~actor ~reason =
  let existing, valid_len = read_commits_unlocked t in
  let all = List.map fst existing in
  let refs = rebuild_refs all in
  let cur_head, cur_schema =
    match Log_refs.find refs entity with
    | None -> (None, None)
    | Some h -> (h.head, h.schema)
  in
  if cur_head <> prev then
    Error
      (Printf.sprintf "conflict on %s: current head is %s" entity
         (Option.value cur_head ~default:"none"))
  else
    let seq =
      match List.rev all with
      | [] -> 1
      | last :: _ -> last.Log_commits.seq + 1
    in
    let prev_chain =
      match List.rev all with
      | [] -> None
      | last :: _ -> Some last.Log_commits.chain
    in
    let schema =
      match (head, schema) with
      | None, None -> None
      | _, Some _ -> schema
      | Some _, None -> cur_schema
    in
    let tx = fresh_uuid () in
    let at = now_iso () in
    let chain =
      Log_commits.chain_hash ~prev_chain ~entity ~prev ~head ~schema ~author
        ~actor ~reason ~tx ~at
    in
    let commit =
      { Log_commits.seq; entity; prev; head; schema; author; actor; reason; tx; at; chain }
    in
    let enc = Csexp.encode (Log_commits.to_record commit) in
    let line = Printf.sprintf "%d:%s\n" (String.length enc) enc in
    let path = t.root / "commits.csexp" in
    let fd = Unix.openfile path [ Unix.O_RDWR; Unix.O_CREAT ] 0o644 in
    Fun.protect ~finally:(fun () -> Unix.close fd) (fun () ->
        Unix.ftruncate fd valid_len;
        ignore (Unix.lseek fd valid_len Unix.SEEK_SET);
        let len = String.length line in
        let rec go off =
          if off < len then
            let n = Unix.write_substring fd line off (len - off) in
            go (off + n)
        in
        go 0;
        Unix.fsync fd);
    Ok commit

let put t ~entity ~prev ~schema ~author ?actor ?reason doc =
  with_lock t (fun () ->
      match schema_by_hash t schema with
      | None -> Error ("unknown schema " ^ schema)
      | Some s -> (
          match Schema.validate_document s doc with
          | Error e -> Error (Schema.string_of_error e)
          | Ok canon ->
              let bytes = Csexp.encode canon in
              let h = put_blob t bytes in
              append_commit_unlocked t ~entity ~prev ~head:(Some h)
                ~schema:(Some schema) ~author ~actor ~reason))

let delete t ~entity ~prev ~author ?actor ?reason () =
  with_lock t (fun () ->
      append_commit_unlocked t ~entity ~prev ~head:None ~schema:None ~author
        ~actor ~reason)

let head t ~entity = Log_refs.find (rebuild_refs (commits t)) entity
let heads t = Log_refs.fold (rebuild_refs (commits t))

let get t ~entity =
  let all = commits t in
  match List.find_opt (fun (c : Log_commits.t) -> c.entity = entity) (List.rev all) with
  | None -> None
  | Some ({ head = None; _ } : Log_commits.t) -> None
  | Some ({ head = Some h; _ } as commit) -> (
      match get_blob t h with
      | None -> None
      | Some bytes -> (
          match Csexp.decode bytes with
          | Ok document -> Some { commit; document }
          | Error _ -> None))
