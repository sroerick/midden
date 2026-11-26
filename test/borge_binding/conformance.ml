(* Independent conformance suite for Midden.Borge_binding
   (spec.midden.borg.schema#schema/borge-binding-tests).

   Black-box: the sample forms are built as [Csexp] values rather than
   parsed from text, so the suite exercises the reader and not the byte
   encoder, and everything goes through [Borge_binding.of_csexp] /
   [Borge_binding.check] / [Borge_binding.schema_hash]. It asserts error
   constructors, never message text. *)

open Midden

let failures = ref 0

let failf fmt =
  Printf.ksprintf
    (fun message ->
      incr failures;
      Printf.printf "borge-binding-conformance: FAIL %s\n" message)
    fmt

let atom spelling = Csexp.Atom spelling
let form items = Csexp.List items
(* Renders a form for a failure message, so a refused sample is diagnosable. *)
let show value = Printf.sprintf "%S" (Csexp.encode value)

let error_tag = function
  | Borge_binding.Malformed _ -> "Malformed"
  | Borge_binding.Bad_hash _ -> "Bad_hash"
  | Borge_binding.Drift _ -> "Drift"

let hex_digit c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')
let lower_hex digest = String.for_all hex_digit digest

(* A pinned hash is "sha256:" and a 64-character lowercase digest. *)
let spelled digest = "sha256:" ^ digest

(* The digest a schema registers under, computed here with Digestif from
   the schema's canonical bytes; the suite never copies an expected hash. *)
let digest_of_schema schema =
  Digestif.SHA256.(
    to_hex (digest_string (Csexp.encode (Schema.to_csexp schema))))

let card_form =
  form
    [ atom "schema"; atom "card";
      form [ atom "version"; atom "1" ];
      form
        [ atom "fields";
          form [ atom "title"; atom ":string" ];
          form [ atom "lane"; atom ":ref"; atom "lane" ] ] ]

let card_schema =
  match Schema.of_csexp card_form with
  | Ok schema -> schema
  | Error error ->
      failf "the sample schema was refused: %s" (Schema.string_of_error error);
      exit 1

let card_digest = digest_of_schema card_schema

let data_model ?well_formed ?lens_total name hash =
  let claims =
    (match well_formed with
     | None -> []
     | Some claim -> [ form [ atom "well-formed"; atom claim ] ])
    @ (match lens_total with
       | None -> []
       | Some claim -> [ form [ atom "lens-total"; atom claim ] ])
  in
  form
    ((atom "data-model" :: atom name :: form [ atom "schema"; atom hash ] :: claims))

let book forms = form forms

(* The claims R3 form: one pin carrying its name, the bare digest and both
   claim citations. *)
let claims_r3 =
  book
    [ form [ atom "borge"; atom "card.2" ];
      data_model ~well_formed:"u.alice.claim.2026-01-01.schema.card.2.card.2"
        ~lens_total:"u.alice.claim.2026-01-01.lens.card.2.card.1-2"
        "card" (spelled card_digest) ]

let check_claims_r3 () =
  match Borge_binding.of_csexp claims_r3 with
  | Error error ->
      failf "the claims R3 book was refused with %s"
        (Borge_binding.string_of_error error)
  | Ok [ pin ] ->
      if not (String.equal pin.Borge_binding.name "card") then
        failf "the pin names %S, expected \"card\"" pin.Borge_binding.name;
      if not (String.equal pin.Borge_binding.hash card_digest) then
        failf "the pin carries %S, expected the bare digest %S"
          pin.Borge_binding.hash card_digest;
      (match pin.Borge_binding.well_formed with
       | Some claim
         when String.equal claim "u.alice.claim.2026-01-01.schema.card.2.card.2" ->
           ()
       | _ -> failf "the pin does not carry its well-formed claim");
      (match pin.Borge_binding.lens_total with
       | Some claim
         when String.equal claim "u.alice.claim.2026-01-01.lens.card.2.card.1-2" ->
           ()
       | _ -> failf "the pin does not carry its lens-total claim")
  | Ok pins -> failf "the claims R3 book produced %d pins, expected 1" (List.length pins)

(* A pin with no claims parses, and check accepts it. *)
let check_pin_without_claims () =
  let document = book [ data_model "card" (spelled card_digest) ] in
  match Borge_binding.of_csexp document with
  | Error error ->
      failf "a claim-less pin was refused with %s"
        (Borge_binding.string_of_error error)
  | Ok [ pin ] -> (
      if pin.Borge_binding.well_formed <> None then
        failf "a claim-less pin reports a well-formed claim";
      if pin.Borge_binding.lens_total <> None then
        failf "a claim-less pin reports a lens-total claim";
      match Borge_binding.check [ pin ] [ ("card", card_schema) ] with
      | Ok () -> ()
      | Error error ->
          failf "check refused a claim-less pin with %s"
            (Borge_binding.string_of_error error))
  | Ok pins -> failf "a claim-less pin produced %d pins, expected 1" (List.length pins)

(* The "sha256:" prefix is stripped: the pin's hash is 64 lowercase hex
   characters and equals the digest of the schema it pins. *)
let check_prefix_stripped () =
  let document = book [ data_model "card" (spelled card_digest) ] in
  match Borge_binding.of_csexp document with
  | Error error ->
      failf "a well-formed pin was refused with %s"
        (Borge_binding.string_of_error error)
  | Ok [ pin ] ->
      if String.length pin.Borge_binding.hash <> 64 then
        failf "the pin's hash is %d characters, expected 64"
          (String.length pin.Borge_binding.hash);
      if not (lower_hex pin.Borge_binding.hash) then
        failf "the pin's hash %S is not lowercase hex" pin.Borge_binding.hash;
      if not (String.equal pin.Borge_binding.hash card_digest) then
        failf "the pin's hash %S differs from the schema digest %S"
          pin.Borge_binding.hash card_digest;
      if not (String.equal (Borge_binding.schema_hash card_schema) card_digest)
      then
        failf "schema_hash %S differs from the Digestif digest computed here %S"
          (Borge_binding.schema_hash card_schema) card_digest
  | Ok pins -> failf "one pin produced %d pins" (List.length pins)

let expect_bad_hash label spelling =
  let document = book [ data_model "card" spelling ] in
  match Borge_binding.of_csexp document with
  | Ok pins ->
      failf "%s was accepted as %d pin(s): %s" label (List.length pins)
        (show document)
  | Error error ->
      let actual = error_tag error in
      if actual <> "Bad_hash" then
        failf "%s was refused with %s, expected Bad_hash" label actual

let check_bad_hash () =
  expect_bad_hash "a hash with no prefix" card_digest;
  expect_bad_hash "a 63-character digest" (spelled (String.sub card_digest 0 63));
  expect_bad_hash "a 65-character digest"
    (spelled (card_digest ^ String.sub card_digest 0 1));
  expect_bad_hash "uppercase hex" (spelled (String.uppercase_ascii card_digest));
  expect_bad_hash "an empty hash" ""

let expect_malformed label document =
  match Borge_binding.of_csexp document with
  | Ok pins ->
      failf "%s was accepted as %d pin(s): %s" label (List.length pins)
        (show document)
  | Error error ->
      let actual = error_tag error in
      if actual <> "Malformed" then
        failf "%s was refused with %s, expected Malformed" label actual

let check_malformed () =
  let hash = spelled card_digest in
  (* a missing schema clause *)
  expect_malformed "a missing schema clause"
    (book [ form [ atom "data-model"; atom "card" ] ]);
  (* a repeated schema clause *)
  expect_malformed "a repeated schema clause"
    (book
       [ form
           [ atom "data-model"; atom "card"; form [ atom "schema"; atom hash ];
             form [ atom "schema"; atom hash ] ] ]);
  (* a claim clause written before the schema clause *)
  expect_malformed "a claim before the schema clause"
    (book
       [ form
           [ atom "data-model"; atom "card";
             form [ atom "well-formed"; atom "u.alice.claim.c.wf" ];
             form [ atom "schema"; atom hash ] ] ]);
  expect_malformed "a lens-total before the schema clause"
    (book
       [ form
           [ atom "data-model"; atom "card";
             form [ atom "lens-total"; atom "u.alice.claim.c.lens" ];
             form [ atom "schema"; atom hash ] ] ]);
  (* an unknown clause *)
  expect_malformed "an unknown clause"
    (book
       [ form
           [ atom "data-model"; atom "card"; form [ atom "schema"; atom hash ];
             form [ atom "unknown"; atom "x" ] ] ]);
  (* a repeated pin name *)
  expect_malformed "a repeated pin name"
    (book
       [ data_model "card" hash;
         data_model ~well_formed:"u.alice.claim.c.wf" "card" hash ]);
  (* a data-model below the root *)
  expect_malformed "a data-model below the root"
    (book [ form [ atom "borge"; data_model "card" hash ] ])

(* A document with no data-model form is Ok []. *)
let check_empty () =
  match Borge_binding.of_csexp (book [ form [ atom "borge"; atom "card.2" ] ]) with
  | Ok [] -> ()
  | Ok pins -> failf "a data-model-free book produced %d pins" (List.length pins)
  | Error error ->
      failf "a data-model-free book was refused with %s"
        (Borge_binding.string_of_error error)

(* Drift names both hashes; an unregistered name reports an empty
   registered string. *)
let other_form =
  form
    [ atom "schema"; atom "lane";
      form [ atom "version"; atom "1" ];
      form [ atom "fields"; form [ atom "key"; atom ":string" ] ] ]

let other_form_digest =
  match Schema.of_csexp other_form with
  | Ok schema -> digest_of_schema schema
  | Error error ->
      failf "the second sample schema was refused: %s"
        (Schema.string_of_error error);
      card_digest

let check_drift () =
  let document = book [ data_model "card" (spelled other_form_digest) ] in
  let other_schema =
    match Schema.of_csexp other_form with
    | Ok schema -> schema
    | Error error ->
        failf "the second sample schema was refused: %s"
          (Schema.string_of_error error);
        card_schema
  in
  match Borge_binding.of_csexp document with
  | Error error ->
      failf "the drifting book was refused with %s"
        (Borge_binding.string_of_error error)
  | Ok [ pin ] ->
      let check_drifted () =
        match Borge_binding.check [ pin ] [ ("card", card_schema) ] with
        | Ok () -> failf "check accepted a pin that differs from the schema"
        | Error (Borge_binding.Drift { name; pinned; registered }) ->
            if not (String.equal name "card") then
              failf "Drift names %S, expected \"card\"" name;
            if not (String.equal pinned other_form_digest) then
              failf "Drift reports pinned %S, expected %S" pinned
                other_form_digest;
            if not (String.equal registered card_digest) then
              failf "Drift reports registered %S, expected %S" registered
                card_digest
        | Error error ->
            failf "check refused a drifting pin with %s, expected Drift"
              (Borge_binding.string_of_error error)
      in
      (* the unregistered name: Drift with an empty registered string *)
      let check_unregistered () =
        match Borge_binding.check [ pin ] [ ("lane", other_schema) ] with
        | Ok () -> failf "check accepted an unregistered pin"
        | Error (Borge_binding.Drift { name; pinned; registered }) ->
            if not (String.equal name "card") then
              failf "Drift names %S, expected \"card\"" name;
            if not (String.equal pinned other_form_digest) then
              failf "unregistered Drift reports pinned %S, expected %S" pinned
                other_form_digest;
            if not (String.equal registered "") then
              failf "unregistered Drift reports registered %S, expected \"\""
                registered
        | Error error ->
            failf "check refused an unregistered pin with %s, expected Drift"
              (Borge_binding.string_of_error error)
      in
      check_drifted ();
      check_unregistered ()
  | Ok pins -> failf "the drifting book produced %d pins" (List.length pins)

(* check refuses a repeated name in the registered list. *)
let check_repeated_registered () =
  let document = book [ data_model "card" (spelled card_digest) ] in
  match Borge_binding.of_csexp document with
  | Error error ->
      failf "the pinned book was refused with %s"
        (Borge_binding.string_of_error error)
  | Ok pins -> (
      match
        Borge_binding.check pins
          [ ("card", card_schema); ("card", card_schema) ]
      with
      | Ok () -> failf "check accepted a repeated registered name"
      | Error error ->
          let actual = error_tag error in
          if actual <> "Malformed" then
            failf "a repeated registered name was refused with %s, expected Malformed"
              actual)

let () =
  check_claims_r3 ();
  check_pin_without_claims ();
  check_prefix_stripped ();
  check_bad_hash ();
  check_malformed ();
  check_empty ();
  check_drift ();
  check_repeated_registered ();
  if !failures > 0 then begin
    Printf.printf "borge-binding-conformance: %d failure(s)\n" !failures;
    exit 1
  end;
  Printf.printf "borge-binding-conformance: ok\n"
