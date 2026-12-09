type location =
  | Span of Sql.Pos.t
  | Properties
  | Statement
[@@deriving json, jsonschema]

type diagnostic = {
  message : string;
  location : location;
}
[@@deriving json, jsonschema]

val diagnostic_of_exn : exn -> diagnostic

val dialect_diagnostics :
  dialect:Dialect.t -> Dialect.dialect_support list -> diagnostic list

(** The semantics schema statements are parsed under, and whether the dialect
    features they use must be supported by its dialect. *)
type schema_dialect =
  | Checked of Dialect_semantics.t
  | Unchecked of Dialect_semantics.t

val context_of_schema_sql :
  ?context:Compile.state ->
  dialect:schema_dialect ->
  string -> (Compile.state, Statements.t * diagnostic * diagnostic list) result

val with_context : ?context:Compile.state -> (unit -> 'a) -> 'a

val parse :
  ?allow_extensions:bool ->
  semantics:Dialect_semantics.t ->
  Statements.t ->
  (Parser.parse_result, diagnostic * diagnostic list) result
val analyze :
  ?allow_extensions:bool ->
  semantics:Dialect_semantics.t ->
  context:Compile.state ->
  Statements.t ->
  ((Parser.parse_result * Syntax.result), diagnostic * diagnostic list) result
