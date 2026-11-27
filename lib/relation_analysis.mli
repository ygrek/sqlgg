type 'statement evaluation = {
  statement : 'statement;
  schema : Sql.schema_column list;
  vars : Sql.var list;
  kind : Stmt.kind;
  uses : Relation_slot.use list;
}

type 'statement t = {
  evaluation : 'statement evaluation;
  relation_slots : Relation_slot.t list;
  scope : Sql.table list -> Sql.table list;
}

val run :
  evaluate:(Relation_slot.binding -> Sql.select_full -> ('statement evaluation, exn) result) ->
  Sql.select_full ->
  Relation_slot.Name.t Sql.located * Relation_slot.Name.t Sql.located list ->
  'statement t
