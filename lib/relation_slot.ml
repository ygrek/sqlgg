open Jsonkit.Primitives

exception Unsupported of string

let () = Printexc.register_printer (function Unsupported msg -> Some msg | _ -> None)

let unsupported ~at fmt = Printf.ksprintf (fun s -> raise (Prelude.At (at, Unsupported s))) fmt

module Name = struct
  type t = string [@@deriving eq, json, jsonschema]
  let of_param_id (id : Sql.param_id) = id.value
  let to_string name = name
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

type instance = { candidate : Relation_candidate.t }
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
