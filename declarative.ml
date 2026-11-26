(* Midden.Declarative (spec.midden.borg.projections#projections/declarative):
   the declarative projection form reader.

   A form is a value, not a program:

     (projection open-cards
       (reads card 2)
       (where (not (= lane "done")))
       (columns name lane priority (owner author))
       (index (lane priority)))

   The clauses are read in exactly the written order reads, group,
   where, columns, index, aggregate, at most once each; [reads] is
   required and the rest are optional. An empty clause that carries
   nothing is refused rather than kept, so [to_csexp] omits an absent
   clause instead of writing an empty one. The reader does not compile
   to a program, evaluate a predicate, read the log or consult a
   schema: whether a named field or column exists at that version is
   the store's check. *)

type cmp = Eq | Ne | Lt | Le | Gt | Ge

type literal = Str of string | Int of int | Bool of bool | Null

type predicate =
  | Compare of string * cmp * literal
  | Not of predicate
  | And of predicate list
  | Or of predicate list

type column = Field of string | Renamed of { output : string; source : string }

type aggregate = Count | Sum of string

type t = {
  name : string;
  schema : string;
  version : int;
  group : string list;
  where : predicate option;
  columns : column list;
  index : string list list;
  aggregates : aggregate list;
}

type error = Malformed of string | Not_retractable of string

let string_of_error = function
  | Malformed detail -> Printf.sprintf "malformed projection form: %s" detail
  | Not_retractable name ->
      Printf.sprintf "aggregate %S is not retractable" name

let cmp_of_spelling = function
  | "=" -> Some Eq
  | "!=" -> Some Ne
  | "<" -> Some Lt
  | "<=" -> Some Le
  | ">" -> Some Gt
  | ">=" -> Some Ge
  | _ -> None

let spelling_of_cmp = function
  | Eq -> "="
  | Ne -> "!="
  | Lt -> "<"
  | Le -> "<="
  | Gt -> ">"
  | Ge -> ">="

(* A canonical integer: an optional '-', digits, no leading zero. A lone
   '-' and any value that does not fit in an [int] are refused. *)
let canonical_int atom =
  let len = String.length atom in
  let is_digit c = c >= '0' && c <= '9' in
  if len = 0 then None
  else
    let start = if atom.[0] = '-' then 1 else 0 in
    if start >= len then None
    else
      let rec all_digits i =
        i >= len || (is_digit atom.[i] && all_digits (i + 1))
      in
      if not (all_digits start) then None
      else if len - start > 1 && atom.[start] = '0' then None
      else if start = 1 && len - start = 1 && atom.[start] = '0' then None
      else int_of_string_opt atom

(* A literal atom is classified once, in this order: a quoted string, then
   true/false, then null, then a canonical integer. Anything else is
   Malformed: a bare word is a field reference, not a literal. *)
let literal_of_atom atom =
  let len = String.length atom in
  if len >= 2 && atom.[0] = '"' && atom.[len - 1] = '"' then
    Ok (Str (String.sub atom 1 (len - 2)))
  else if String.equal atom "true" then Ok (Bool true)
  else if String.equal atom "false" then Ok (Bool false)
  else if String.equal atom "null" then Ok Null
  else (
    match canonical_int atom with
    | Some value -> Ok (Int value)
    | None ->
        Error
          (Malformed
             (Printf.sprintf "%S is not a literal: quote a string, or use true, false, null or a canonical integer"
                atom)))

let rec predicate_of_csexp = function
  | Csexp.List [ Csexp.Atom operator; Csexp.Atom field; literal_form ] -> (
      match cmp_of_spelling operator with
      | None -> Error (Malformed (Printf.sprintf "unknown comparison %S" operator))
      | Some cmp ->
          if String.equal field "" then
            Error (Malformed "a comparison needs a non-empty field")
          else (
            match literal_form with
            | Csexp.Atom literal -> (
                match literal_of_atom literal with
                | Error _ as error -> error
                | Ok literal -> Ok (Compare (field, cmp, literal)))
            | _ -> Error (Malformed "a comparison literal is an atom")))
  | Csexp.List [ Csexp.Atom "not"; inner ] -> (
      match predicate_of_csexp inner with
      | Error _ as error -> error
      | Ok inner -> Ok (Not inner))
  | Csexp.List (Csexp.Atom ("and" | "or" as connective) :: rest) ->
      if rest = [] then
        Error (Malformed (Printf.sprintf "(%s ...) needs at least one predicate" connective))
      else (
        match predicates_of_csexp rest with
        | Error _ as error -> error
        | Ok predicates ->
            Ok (if String.equal connective "and" then And predicates else Or predicates))
  | Csexp.List (Csexp.Atom operator :: _) ->
      Error (Malformed (Printf.sprintf "unknown predicate operator %S" operator))
  | _ -> Error (Malformed "a predicate is a list")

and predicates_of_csexp forms =
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | form :: rest -> (
        match predicate_of_csexp form with
        | Error _ as error -> error
        | Ok predicate -> go (predicate :: acc) rest)
  in
  go [] forms

let column_of_csexp = function
  | Csexp.Atom field ->
      if String.equal field "" then Error (Malformed "a column name is empty")
      else Ok (Field field)
  | Csexp.List [ Csexp.Atom output; Csexp.Atom source ] ->
      if String.equal output "" || String.equal source "" then
        Error (Malformed "a rename needs two non-empty names")
      else Ok (Renamed { output; source })
  | _ -> Error (Malformed "a column is a field atom or (output source)")

let columns_of_csexp forms =
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | form :: rest -> (
        match column_of_csexp form with
        | Error _ as error -> error
        | Ok column -> go (column :: acc) rest)
  in
  go [] forms

let aggregate_of_csexp = function
  | Csexp.List [ Csexp.Atom "count" ] -> Ok Count
  | Csexp.List [ Csexp.Atom "sum"; Csexp.Atom field ] ->
      if String.equal field "" then Error (Malformed "sum needs a non-empty field")
      else Ok (Sum field)
  | Csexp.List (Csexp.Atom ("min" | "max" | "distinct" as name) :: _) ->
      Error (Not_retractable name)
  | Csexp.List [ Csexp.Atom "count"; _ ] ->
      Error (Malformed "count takes no argument")
  | Csexp.List (Csexp.Atom name :: _) ->
      Error (Malformed (Printf.sprintf "unknown aggregate %S" name))
  | _ -> Error (Malformed "an aggregate is a list")

let aggregates_of_csexp forms =
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | form :: rest -> (
        match aggregate_of_csexp form with
        | Error _ as error -> error
        | Ok aggregate -> go (aggregate :: acc) rest)
  in
  go [] forms

(* A version is canonical decimal: no sign, no leading zero, no lone '-',
   and it must fit in an [int]. Version 0 is legal. *)
let version_of_atom atom =
  let len = String.length atom in
  let is_digit c = c >= '0' && c <= '9' in
  let rec all_digits i = i >= len || (is_digit atom.[i] && all_digits (i + 1)) in
  if len = 0 || not (all_digits 0) then
    Error (Malformed (Printf.sprintf "version %S is not canonical decimal" atom))
  else if len > 1 && atom.[0] = '0' then
    Error (Malformed (Printf.sprintf "version %S is not canonical decimal" atom))
  else (
    match int_of_string_opt atom with
    | None -> Error (Malformed (Printf.sprintf "version %S does not fit an int" atom))
    | Some version -> Ok version)

(* A group field is a non-empty atom, and a group field repeats at most
   once: the group is the set of source fields an aggregate counts per. *)
let group_of_csexp forms =
  let rec go seen acc = function
    | [] -> Ok (List.rev acc)
    | Csexp.Atom field :: rest ->
        if String.equal field "" then Error (Malformed "a group field is empty")
        else if List.mem field seen then
          Error (Malformed (Printf.sprintf "duplicate group field %S" field))
        else go (field :: seen) (field :: acc) rest
    | _ -> Error (Malformed "a group field is a bare atom")
  in
  go [] [] forms

let index_of_csexp forms =
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | Csexp.List columns :: rest -> (
        let rec names seen acc = function
          | [] -> Ok (List.rev acc)
          | Csexp.Atom column :: tl ->
              if String.equal column "" then
                Error (Malformed "an index column is empty")
              else if List.mem column seen then
                Error (Malformed (Printf.sprintf "duplicate index column %S" column))
              else names (column :: seen) (column :: acc) tl
          | _ -> Error (Malformed "an index column is a bare atom")
        in
        match names [] [] columns with
        | Error _ as error -> error
        | Ok [] -> Error (Malformed "an index list is empty")
        | Ok columns -> go (columns :: acc) rest)
    | _ -> Error (Malformed "an index entry is a list of columns")
  in
  go [] forms

(* The declared clauses have one written order: reads, group, where,
   columns, index, aggregate. A clause whose rank is not greater than the
   previous one is repeated or out of order, and both are [Malformed]. *)
let clause_rank = function
  | "group" -> Some 1
  | "where" -> Some 2
  | "columns" -> Some 3
  | "index" -> Some 4
  | "aggregate" -> Some 5
  | _ -> None

let check_clause_order forms =
  let rec go previous = function
    | [] -> Ok ()
    | Csexp.List (Csexp.Atom keyword :: _) :: tl -> (
        match clause_rank keyword with
        | None -> go previous tl
        | Some rank ->
            if rank <= previous then
              Error
                (Malformed
                   (Printf.sprintf "clause %S is repeated or out of order" keyword))
            else go rank tl)
    | _ -> Ok ()
  in
  go 0 forms

let expected_shape =
  "expected (projection <name> (reads <schema> <version>) [(group <field>...)] \
   [(where <predicate>)] [(columns <column>...)] [(index (<column>...)...)] \
   [(aggregate (<aggregate>)...)]"

let of_csexp = function
  | Csexp.List
      (Csexp.Atom "projection" :: Csexp.Atom name ::
       Csexp.List [ Csexp.Atom "reads"; Csexp.Atom schema; Csexp.Atom version ] ::
       rest) ->
      if String.equal name "" then Error (Malformed "projection name is empty")
      else if String.equal schema "" then Error (Malformed "reads needs a schema name")
      else (
        match version_of_atom version with
        | Error _ as error -> error
        | Ok version ->
            match check_clause_order rest with
            | Error _ as error -> error
            | Ok () ->
              let rec clauses state = function
              | [] -> Ok state
              | Csexp.List (Csexp.Atom keyword :: payload) :: tl -> (
                  match keyword with
                  | "reads" -> Error (Malformed "repeated reads clause")
                  | "group" -> (
                      if state.group <> [] then Error (Malformed "repeated group clause")
                      else if payload = [] then Error (Malformed "empty group clause")
                      else (
                        match group_of_csexp payload with
                        | Error _ as error -> error
                        | Ok group -> clauses { state with group } tl))
                  | "where" -> (
                      match (state.where, payload) with
                      | Some _, _ -> Error (Malformed "repeated where clause")
                      | None, [ predicate ] -> (
                          match predicate_of_csexp predicate with
                          | Error _ as error -> error
                          | Ok where -> clauses { state with where = Some where } tl)
                      | None, _ ->
                          Error (Malformed "a where clause carries one predicate"))
                  | "columns" -> (
                      if state.columns <> [] then
                        Error (Malformed "repeated columns clause")
                      else if payload = [] then Error (Malformed "empty columns clause")
                      else (
                        match columns_of_csexp payload with
                        | Error _ as error -> error
                        | Ok columns ->
                            let rec duplicate = function
                              | [] -> None
                              | left :: tl ->
                                  let output = function
                                    | Field name -> name
                                    | Renamed { output; _ } -> output
                                  in
                                  (match
                                     List.find_opt
                                       (fun right -> String.equal (output left) (output right))
                                       tl
                                   with
                                  | Some _ -> Some (output left)
                                  | None -> duplicate tl)
                            in
                            (match duplicate columns with
                            | Some output -> Error (Malformed (Printf.sprintf "duplicate column output %S" output))
                            | None -> clauses { state with columns } tl)))
                  | "index" -> (
                      if state.index <> [] then Error (Malformed "repeated index clause")
                      else if payload = [] then Error (Malformed "empty index clause")
                      else (
                        match index_of_csexp payload with
                        | Error _ as error -> error
                        | Ok index -> clauses { state with index } tl))
                  | "aggregate" -> (
                      if state.aggregates <> [] then
                        Error (Malformed "repeated aggregate clause")
                      else if payload = [] then Error (Malformed "empty aggregate clause")
                      else (
                        match aggregates_of_csexp payload with
                        | Error _ as error -> error
                        | Ok aggregates -> clauses { state with aggregates } tl))
                  | _ ->
                      Error
                        (Malformed
                           (Printf.sprintf "unknown projection clause %S" keyword)))
              | _ -> Error (Malformed expected_shape)
            in
            (match
               clauses
                 {
                   name;
                   schema;
                   version;
                   group = [];
                   where = None;
                   columns = [];
                   index = [];
                   aggregates = [];
                 }
                 rest
             with
            | Error _ as error -> error
            | Ok state ->
                (* [group] and [index] start empty, so an empty clause and an
                   absent clause would otherwise be indistinguishable; the
                   check above refuses an empty clause as written, and the
                   parser refuses a repeated one, so the parsed lists are
                   exactly the written clauses. *)
                Ok state))
  | _ -> Error (Malformed expected_shape)

let render_literal = function
  | Str value -> Csexp.Atom ("\"" ^ value ^ "\"")
  | Int value -> Csexp.Atom (string_of_int value)
  | Bool value -> Csexp.Atom (if value then "true" else "false")
  | Null -> Csexp.Atom "null"

let rec render_predicate = function
  | Compare (field, cmp, literal) ->
      Csexp.List
        [ Csexp.Atom (spelling_of_cmp cmp); Csexp.Atom field; render_literal literal ]
  | Not inner -> Csexp.List [ Csexp.Atom "not"; render_predicate inner ]
  | And predicates ->
      Csexp.List (Csexp.Atom "and" :: List.map render_predicate predicates)
  | Or predicates ->
      Csexp.List (Csexp.Atom "or" :: List.map render_predicate predicates)

let render_column = function
  | Field field -> Csexp.Atom field
  | Renamed { output; source } ->
      Csexp.List [ Csexp.Atom output; Csexp.Atom source ]

let render_aggregate = function
  | Count -> Csexp.List [ Csexp.Atom "count" ]
  | Sum field -> Csexp.List [ Csexp.Atom "sum"; Csexp.Atom field ]

let to_csexp (projection : t) =
  let clause keyword payload = if payload = [] then [] else [ Csexp.List (Csexp.Atom keyword :: payload) ] in
  Csexp.List
    ([ Csexp.Atom "projection"; Csexp.Atom projection.name;
       Csexp.List
         [ Csexp.Atom "reads"; Csexp.Atom projection.schema;
           Csexp.Atom (string_of_int projection.version) ] ]
    @ clause "group" (List.map (fun field -> Csexp.Atom field) projection.group)
    @ (match projection.where with
      | None -> []
      | Some where -> [ Csexp.List [ Csexp.Atom "where"; render_predicate where ] ])
    @ clause "columns" (List.map render_column projection.columns)
    @ clause "index"
        (List.map
           (fun columns ->
             Csexp.List (List.map (fun column -> Csexp.Atom column) columns))
           projection.index)
    @ clause "aggregate" (List.map render_aggregate projection.aggregates))

(* The hash identifies the declaration, not its spelling: [Csexp.encode] of
   the canonical rendering is the hashed byte string, so whitespace and
   clause spelling cannot move it while order inside a clause can. *)
let form_hash (projection : t) =
  Digestif.SHA256.(to_hex (digest_string (Csexp.encode (to_csexp projection))))
