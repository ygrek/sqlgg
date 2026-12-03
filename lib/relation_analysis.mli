(** A statement typed once, with the columns of its relation slots left open *)
type 'statement evaluation = {
  statement : 'statement;
  schema : Sql.schema_column list;
  vars : Sql.var list;
  kind : Stmt.kind;
  demands : Relation_slot.demand list;
}

type 'statement t = {
  evaluation : 'statement evaluation;  (** with the first relation of every slot chosen *)
  relation_slots : Relation_slot.t list;
  scope : Sql.table list -> Sql.table list;
  first_instance : Sql.Type.t -> Sql.Type.t;  (** a type of the statement with the first relation of every slot chosen *)
}

(** Types the statement once and offers for every slot it has the loaded relations that meet what it asks of the slot *)
val run : evaluate:(Sql.select_full -> ('statement evaluation, exn) result) -> Sql.select_full -> 'statement t
