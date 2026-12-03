type t = private {
  table : Sql.table;
  builder : string;
}
[@@deriving json, jsonschema]

type error = Name_collision of { builder : string; first : string; second : string }

val show_error : error -> string

val source_name : t -> string

val all : unit -> (t list, error) result
