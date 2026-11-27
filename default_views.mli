(* Public interface for Midden.Default_views
   (spec.midden.borg.projections#projections/default-views). *)

type sql_type =
  | Text
  | Bigint
  | Boolean
  | Timestamptz
  | Bytea
  | Uuid
  | Jsonb
  | Array of sql_type

type column = { name : string; typ : sql_type; nullable : bool }

type error = Clash of string

val column_plan : Schema.schema -> (column list, error) result

val string_of_sql_type : sql_type -> string

val string_of_error : error -> string
