type origin =
  | Table of Sql.table
  | Query of Shared_queries.entry
[@@deriving json, jsonschema]

type t = private {
  origin : origin;
  builder : string;
  constructor : string;
}
[@@deriving json, jsonschema]

type error = Name_collision of { builder : string; first : string; second : string }

val show_error : error -> string

val source_name : t -> string

val all : unit -> (t list, error) result
