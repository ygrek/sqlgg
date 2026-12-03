type accepted

type t = private {
  schema : Sql.schema_column list;
  vars : Sql.var list;
  source_parameters : Source_parameter.t list;
  accepted : accepted;
}

val run :
  evaluate:(Sql.select_full -> (Sql.schema * Sql.var list, exn) result) ->
  schema:Sql.schema_column list -> vars:Sql.var list -> demands:Source_parameter.demand list -> t option

val offered_columns : t -> string -> Sql.schema

val first_instance : t -> Sql.Type.t -> Sql.Type.t
