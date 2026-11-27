(* Independent conformance suite for Midden.Personal
   (spec.midden.borg.projections#projections/personal-data). *)

open Midden

let failures = ref 0

let failf fmt =
  Printf.ksprintf
    (fun message ->
      incr failures;
      Printf.printf "personal-conformance: FAIL %s\n" message)
    fmt

let a_field name modifiers =
  { Schema.name; typ = Schema.Atom Schema.String; modifiers }

let schema fields =
  { Schema.name = "person"; version = 1; fields; lens = None }

let check_personal () =
  let value = schema [ a_field "email" [ Schema.Personal ] ] in
  if not (Personal.is_personal value "email") then
    failf "a personal field was not personal";
  if Personal.is_personal value "other" then
    failf "an unknown field was called personal";
  (match Personal.projectable value "email" with
  | Error (Personal.Personal_field "email") -> ()
  | Error error -> failf "projectable refused with %s" (Personal.string_of_error error)
  | Ok () -> failf "projectable accepted a personal field");
  if Personal.projectable value "other" <> Ok () then
    failf "projectable refused an unknown (non-personal) field"

let check_duplicate_fields () =
  let value =
    schema
      [ a_field "email" []; a_field "email" [ Schema.Personal ] ]
  in
  if not (Personal.is_personal value "email") then
    failf "is_personal inspected only the first duplicate field";
  match Personal.projectable value "email" with
  | Error (Personal.Personal_field "email") -> ()
  | _ -> failf "projectable accepted a duplicated personal field"

let is_lower_hex value =
  String.length value = 64
  && String.for_all
       (fun c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f'))
       value

let check_handle () =
  let handle = Personal.handle ~entity:"entity-1" ~field:"email" in
  let expected =
    Digestif.SHA256.(
      to_hex (digest_string ("entity-1\x00email")))
  in
  if handle <> expected then
    failf "handle did not hash entity, NUL and field";
  if not (is_lower_hex handle) then failf "handle is not lowercase hex";
  if handle <> Personal.handle ~entity:"entity-1" ~field:"email" then
    failf "handle is not stable";
  if handle = Personal.handle ~entity:"entity-2" ~field:"email" then
    failf "handle does not depend on the entity";
  if handle = Personal.handle ~entity:"entity-1" ~field:"phone" then
    failf "handle does not depend on the field"

let () =
  check_personal ();
  check_duplicate_fields ();
  check_handle ();
  if !failures > 0 then begin
    Printf.printf "personal-conformance: %d failure(s)\n" !failures;
    exit 1
  end;
  Printf.printf "personal-conformance: ok\n"
