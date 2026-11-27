open Jsonkit.Primitives

exception Unsupported of string

let () = Printexc.register_printer (function Unsupported msg -> Some msg | _ -> None)

let unsupported ~at fmt = Printf.ksprintf (fun s -> raise (Prelude.At (at, Unsupported s))) fmt

module Name = struct
  type t = string [@@deriving eq, ord, hash, json, jsonschema]
  let of_param_id (id : Sql.param_id) = id.value
  let to_string name = name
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
  | Any -> None

let in_select statement =
  let open Sql in
  let opt f = Stdlib.Option.fold ~none:[] ~some:f in
  let rec expr e =
    let own =
      match e with
      | SelectExpr (select, _) -> select_full select
      | Value _ | Param _ | Inparam _ | Column _ | Of_values _ | Choices _ | InChoice _ | OptionActions _ | Fun _
      | InTupleList _ | Case _ -> []
    in
    own @ List.concat_map expr (sub_exprs e)
  and order items = List.concat_map (fun (e, _) -> expr e) items
  and source (kind, _) =
    match kind with
    | `RelationSlot id -> Stdlib.Option.to_list (Stdlib.Option.map (fun name -> { id with value = name }) (Name.of_param_id id))
    | `Select select -> select_full select
    | `Table _ -> []
    | `Nested from -> nested from
    | `ValueRows { row_constructor_list; row_order; row_limit = _ } ->
      let rows =
        match row_constructor_list with
        | RowExprList rows -> List.concat_map (List.concat_map expr) rows
        | RowParam _ -> []
      in
      rows @ order row_order
  and nested (base, joins) =
    source base
    @ List.concat_map (fun { value = (joined, _, cond); _ } ->
        source joined @ (match cond with Schema.Join.On e -> expr e | Default | Natural | Using _ -> []))
        joins
  and select { columns; from; where; group; having; source_pos = _ } =
    List.concat_map (fun (c : column) -> match c.value with All | AllOf _ -> [] | Expr (e, _) -> expr e.value) columns
    @ opt nested from @ opt expr where @ List.concat_map expr group @ opt expr having
  and select_complete { select = (first, rest); order = ordered_by; limit = _; select_row_locking = _ } =
    select first @ List.concat_map (fun (_, s) -> select s) rest @ order ordered_by
  and select_full { select_complete = complete; cte } =
    opt (fun { cte_items; _ } ->
      List.concat_map (fun item ->
        match item.stmt with
        | CteInline complete -> select_complete complete
        | CteSharedQuery _ -> [])
        cte_items)
      cte
    @ select_complete complete
  in
  Prelude.unique_by ~equal:Name.equal ~hash:Name.hash ~key:(fun (slot : _ located) -> slot.value)
    (List.stable_sort (fun (a : _ located) (b : _ located) -> Pos.compare a.pos b.pos) (select_full statement))

type binding =
  | Outside_select
  | Open
  | Bound of Name.t * Sql.schema

type use = { column : column; pos : Sql.Pos.t; expected : kind_class list }

type own_param = { name : string; param : Sql.Type.t Sql.param; meta : Sql.Meta.t }
[@@deriving json, jsonschema]

type index =
  | Column of int
  | Parameter of string
  | Coupling of column
[@@deriving eq]

type evidence =
  | Column_type of int * Sql.attr
  | Parameter_type of string * (Sql.Type.t * Sql.Meta.t)
  | Coupling_kind of column * kind_class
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
