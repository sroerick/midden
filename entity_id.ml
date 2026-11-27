(* Deterministic UUIDv5-shaped entity identifiers over SHA-256. *)

let hex = "0123456789abcdef"

let of_key ~namespace key =
  let raw = Digestif.SHA256.(to_raw_string (digest_string (namespace ^ "\x00" ^ key))) in
  let b = Bytes.of_string (String.sub raw 0 16) in
  (* Set RFC 4122 version 5 (0101xxxx) and variant (10xxxxxx). *)
  Bytes.set b 6 (Char.chr ((Char.code (Bytes.get b 6) land 0x0f) lor 0x50));
  Bytes.set b 8 (Char.chr ((Char.code (Bytes.get b 8) land 0x3f) lor 0x80));
  let out = Bytes.create 36 in
  let pos = ref 0 in
  for i = 0 to 15 do
    if i = 4 || i = 6 || i = 8 || i = 10 then begin
      Bytes.set out !pos '-';
      incr pos
    end;
    let c = Char.code (Bytes.get b i) in
    Bytes.set out !pos hex.[c lsr 4];
    incr pos;
    Bytes.set out !pos hex.[c land 0x0f];
    incr pos
  done;
  Bytes.unsafe_to_string out
