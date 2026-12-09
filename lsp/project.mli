type t = private {
  schema_files : string list;
  semantics : Dialect_semantics.t;
  watch_paths : string list;
}

type error

val default : t
val locate : string -> string option
val load : string -> (t, error) result
val error_message : error -> string
