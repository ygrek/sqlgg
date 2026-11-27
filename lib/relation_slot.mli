exception Unsupported of string

val unsupported : at:Sql.Pos.t -> ('a, unit, string, 'b) format4 -> 'a

module Name : sig
  type t [@@deriving eq, ord, hash, json, jsonschema]
  val of_param_id : Sql.param_id -> t option
  val to_string : t -> string
end

type column = { slot : Name.t; column : string } [@@deriving eq, ord, hash, json, jsonschema]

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

val in_select : Sql.select_full -> Name.t Sql.located list

type binding =
  | Outside_select
  | Open
  | Bound of Name.t * Sql.schema

type use = {
  column : column;
  pos : Sql.Pos.t;
  expected : kind_class list;
}

type own_param = { name : string; param : Sql.Type.t Sql.param; meta : Sql.Meta.t }
[@@deriving json, jsonschema]

type index =
  | Column of int
  | Parameter of string
  | Coupling of column

val equal_index : index -> index -> bool

type evidence =
  | Column_type of int * Sql.attr
  | Parameter_type of string * (Sql.Type.t * Sql.Meta.t)
  | Coupling_kind of column * kind_class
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
