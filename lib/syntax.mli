open Sql

module Config: sig
  val debug : bool ref
  val dynamic_select : bool ref
end

type source_table

val source_table_columns : source_table -> table

type select_scope = {
  pos : Pos.t;
  src_tbls : source_table list;
  cte_tables : table list;
  table_aliases : table_alias list;
}

type stmt_annotations = {
  src_tbls : source_table list;
  cte_defs : (table located * Pos.t list) list;
  table_aliases : table_alias list;
  table_defs : (table_name located * string located list) list;
  expr_types : Type.t located list;
  result_aliases : attr located list;
  select_scopes : select_scope list;
}

type signature = {
  sql : string;
  schema : schema_column list;
  vars : var list;
  kind : Stmt.kind;
}
[@@deriving show, eq, json, jsonschema]

type result = {
  typed : signature;
  dialect_features : Dialect.dialect_support list;
  annotations : stmt_annotations;
  source_parameters : Source_parameter.t list;
}

val no_stmt_annotations : stmt_annotations

val scope_of : Dialect_semantics.t -> ?cte:cte -> nested option -> stmt_annotations

val parse : Dialect_semantics.t -> string -> result
val eval_parsed : Dialect_semantics.t -> string -> Parser.parse_result -> result
