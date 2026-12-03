open Jsonkit.Primitives

exception Unsupported of string

let () = Printexc.register_printer (function Unsupported msg -> Some msg | _ -> None)

let unsupported ~at fmt = Printf.ksprintf (fun s -> raise (Prelude.At (at, Unsupported s))) fmt

module Name = struct
  type t = string [@@deriving eq, json, jsonschema]
  let of_param_id (id : Sql.param_id) = id.value
  let to_string name = name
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
[@@deriving eq, json, jsonschema] [@@compact_variants]

let kind_class (typ : Sql.Type.t) =
  match typ.t with
  | Int -> Some Int_kind
  | UInt64 -> Some UInt64_kind
  | Text | StringLiteral _ | Json_path | One_or_all -> Some Text_kind
  | Blob -> Some Blob_kind
  | Float | FloatingLiteral _ -> Some Float_kind
  | Decimal _ -> Some Decimal_kind
  | Bool -> Some Bool_kind
  | Datetime -> Some Datetime_kind
  | Json -> Some Json_kind
  | Union { ctors; _ } -> Some (Enum_kind (Sql.Type.Enum_kind.Ctors.elements ctors))
  | Any | Row_field _ -> None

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
  | Open of (demand -> unit)

let ask binding demand =
  match binding with
  | Open ask -> ask demand
  | Outside_select -> ()

let unified binding order (types : Sql.Type.t list) =
  match List.find_map (fun (typ : Sql.Type.t) -> match typ.t with Row_field column -> Some column | _ -> None) types with
  | None -> Fun.id
  | Some column ->
    let kinds = List.filter_map (fun (typ : Sql.Type.t) -> match typ.t with Any -> None | kind -> Some kind) types in
    if List.exists (fun kind -> not (Sql.Type.equal_kind kind (Row_field column))) kinds then
      ask binding (Fits { column; order; kinds });
    fun (typ : Sql.Type.t) -> match typ.t with Any -> typ | _ -> { typ with t = Row_field column }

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
  | Coupling_kind of Sql.Type.row_field * kind_class
[@@deriving json, jsonschema]

let index = function
  | Column_type (i, _) -> Column i
  | Parameter_type (name, _) -> Parameter name
  | Coupling_kind (column, _) -> Coupling column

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

let instances t = fst t.instances :: snd t.instances
let indices t = List.map index (fst t.instances).evidence
