exception Unsupported of string

val unsupported : at:Sql.Pos.t -> ('a, unit, string, 'b) format4 -> 'a

module Name : sig
  type t [@@deriving eq, json, jsonschema]
  val of_param_id : Sql.param_id -> t option
  val to_string : t -> string
end

type kind_class =
  | Int_kind
  | UInt64_kind
  | Text_kind
  | Blob_kind
  | Float_kind
  | Decimal_kind
  | Bool_kind
  | Datetime_kind
  | Json_kind
  | Enum_kind of string list
[@@deriving eq, json, jsonschema]

val kind_class : Sql.Type.t -> kind_class option

(** What is asked of the kind of a column of a slot unified with other kinds,
    in the order of kinds ([Sql.Type.order_kind]) *)
type order =
  | Comparable  (** they have a common type, as when compared *)
  | Upper_bound  (** their supertype is the type of a value: it has to be of the type of the column *)
  | Lower_bound  (** their subtype is the type of a value: it has to be of the type of the column *)

(** What a statement asks of the relation chosen for a slot *)
type demand =
  | Has of { column : Sql.Type.row_field; pos : Sql.Pos.t }
  | Lacks of Sql.Type.row_field  (** a column referenced without a table has to stay unambiguous *)
  | Fits of { column : Sql.Type.row_field; order : order; kinds : Sql.Type.kind list }
      (** the kinds unified, in the order they are, [Row_field] where they are of columns of slots: of [column] itself too *)

(** Whether a statement may have relation slots. The columns of a slot are an open row:
    a column referenced through the alias of a slot is typed [Sql.Type.Row_field],
    and what the statement does with it is asked of the relation chosen. *)
type binding =
  | Outside_select
  | Open of (demand -> unit)

val ask : binding -> demand -> unit

(** Unifies the kinds of [types] on the column of a slot among them, if any: asks the rest of that column
    and tells how to see each of the types as the column. The kind of a column orders with no other kind,
    whether they fit is known when a relation is chosen. *)
val unified : binding -> order -> Sql.Type.t list -> Sql.Type.t -> Sql.Type.t

type own_param = { name : string; param : Sql.Type.t Sql.param; meta : Sql.Meta.t }
[@@deriving json, jsonschema]

type index =
  | Column of int
  | Parameter of string
  | Coupling of Sql.Type.row_field

val equal_index : index -> index -> bool

type evidence =
  | Column_type of int * Sql.attr
  | Parameter_type of string * (Sql.Type.t * Sql.Meta.t)
  | Coupling_kind of Sql.Type.row_field * kind_class
[@@deriving json, jsonschema]

val index : evidence -> index

type instance = {
  candidate : Relation_candidate.t;
  own_params : own_param list;
  evidence : evidence list;
}
[@@deriving json, jsonschema]

type rejection = { rejected : Relation_candidate.t; reason : string }
[@@deriving json, jsonschema]

type t = {
  name : Name.t;
  instances : instance * instance list;
  rejections : rejection list;
}
[@@deriving json, jsonschema]

val instances : t -> instance list

val indices : t -> index list
