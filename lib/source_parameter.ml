open Jsonkit.Primitives

module Kind_class = struct
  type t =
    | Int
    | UInt64
    | Text
    | Blob
    | Float
    | Decimal
    | Bool
    | Datetime
    | Json
    | Enum of string list
  [@@deriving eq, show { with_path = false }, json, jsonschema] [@@compact_variants]

  let of_type (typ : Sql.Type.t) : t option =
    match typ.t with
    | Int -> Some Int
    | UInt64 -> Some UInt64
    | Text | StringLiteral _ | Json_path | One_or_all -> Some Text
    | Blob -> Some Blob
    | Float | FloatingLiteral _ -> Some Float
    | Decimal _ -> Some Decimal
    | Bool -> Some Bool
    | Datetime -> Some Datetime
    | Json -> Some Json
    | Union { ctors; _ } -> Some (Enum (Sql.Type.Enum_kind.Ctors.elements ctors))
    | Any | Row_field _ | Compound _ -> None
end

type order =
  | Comparable
  | Upper_bound
  | Lower_bound

type demand =
  | Has of { column : Sql.Type.row_field; pos : Sql.Pos.t }
  | Lacks of Sql.Type.row_field
  | Fits of { column : Sql.Type.row_field; order : order; kinds : Sql.Type.kind list }

type binding =
  | Outside_select
  | Inside_recursive_cte
  | Open of (demand -> unit)

let ask binding demand =
  match binding with
  | Open ask -> ask demand
  | Outside_select | Inside_recursive_cte -> ()

let unified binding order (types : Sql.Type.t list) =
  match List.find_map (fun (typ : Sql.Type.t) -> Sql.Type.row_field_of_kind typ.t) types with
  | None -> Fun.id
  | Some column ->
    let kinds = List.filter_map (fun (typ : Sql.Type.t) -> if Sql.Type.is_any typ then None else Some typ.t) types in
    if List.exists (fun kind -> not (Sql.Type.equal_kind kind (Row_field column))) kinds then
      ask binding (Fits { column; order; kinds });
    fun (typ : Sql.Type.t) -> if Sql.Type.is_any typ then typ else { typ with t = Row_field column }

type own_param = { name : string; param : Sql.Type.t Sql.param; meta : Sql.Meta.t }
[@@deriving json, jsonschema]

type index =
  | Column of int
  | Parameter of string
  | Coupling of Sql.Type.row_field
[@@deriving eq]

type evidence =
  | Column_type of int * Sql.attr
  | Parameter_type of string * (Sql.Type.t * Sql.Meta.t)
  | Coupling_kind of Sql.Type.row_field * Kind_class.t
[@@deriving json, jsonschema]

let index = function
  | Column_type (i, _) -> Column i
  | Parameter_type (name, _) -> Parameter name
  | Coupling_kind (column, _) -> Coupling column

type parameter_occurrence =
  | Anonymous of Sql.Pos.t
  | List_element of Sql.Pos.t * int
[@@deriving json, jsonschema]

type parameter_variation = {
  occurrence : parameter_occurrence;
  domain : Sql.Type.t;
  meta : Sql.Meta.t;
}
[@@deriving json, jsonschema]

type candidate =
  | Table of Sql.table_name
  | Query of { name : string; sql : string }
[@@deriving json, jsonschema]

let source_name = function
  | Table name -> Sql.show_table_name name
  | Query { name; sql = _ } -> "&" ^ name

type instance = {
  candidate : candidate;
  own_params : own_param list;
  evidence : evidence list;
  parameter_variations : parameter_variation list; [@default []] [@drop_default_if_json_equal]
}
[@@deriving json, jsonschema]

type rejection = { rejected : candidate; reason : string }
[@@deriving json, jsonschema]

type t = {
  name : string;
  instances : instance * instance list;
  rejections : rejection list;
}
[@@deriving json, jsonschema]

let instances t = fst t.instances :: snd t.instances
let indices t = List.map index (fst t.instances).evidence
