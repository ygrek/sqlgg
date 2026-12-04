open Printf
open ExtLib
open Prelude
open Sql
open Source_parameter

type relation = {
  candidate : Source_parameter.candidate;
  columns : Sql.schema;
  own_params : own_param list;
  couplings : evidence list;
}

type source_parameter = {
  name : string;
  relations : relation * relation list;
  rejections : rejection list;
}

type place =
  | Result_column of int
  | Named_parameter of string
  | Other_parameter of parameter_occurrence

type accepted = {
  source_parameters : source_parameter list;
  value_groups : Sql.Type.row_field list list;
}

type t = {
  schema : Sql.schema_column list;
  vars : Sql.var list;
  source_parameters : Source_parameter.t list;
  accepted : accepted;
}

let of_source_parameter name (field : Type.row_field) = String.equal field.source_parameter name

let instantiations { source_parameters; value_groups; _ } (a : attr) =
  let of_one_type field =
    Option.default [ field ] (List.find_opt (List.exists (Type.equal_row_field field)) value_groups)
  in
  let nullable = Type.nullable_as_fields a.domain in
  let kind_fields = Option.map of_one_type (Type.row_field_of_kind a.domain.t) in
  let fields = Option.default nullable kind_fields in
  let owners = List.filter_map (fun s ->
    Option.map (fun field -> s, field) (List.find_opt (of_source_parameter s.name) fields)) source_parameters in
  let told_by_all =
    List.for_all (fun (s, _) -> List.exists (of_source_parameter s.name) nullable) owners
    && List.for_all (fun field -> List.exists (fun (s, _) -> of_source_parameter s.name field) owners) nullable
  in
  List.map (fun (s, field) ->
    let own_nullable = List.filter (of_source_parameter s.name) nullable in
    s, fun (relation : relation) ->
      let column (field : Type.row_field) = Schema.find relation.columns field.column in
      let t, meta = match kind_fields with
        | None -> a.domain.t, a.meta
        | Some _ ->
          let attr = column field in
          (value_domain attr).t, Meta.shared [ attr.meta; a.meta ]
      in
      let nullability = match nullable with
        | [] -> a.domain.nullability
        | _ :: _ ->
          let strict field = Type.is_strict (value_domain (column field)) in
          if told_by_all && List.for_all strict own_nullable then Type.Strict else Nullable
      in
      { a with domain = { t; nullability }; meta })
    owners

let first_attr accepted a =
  match instantiations accepted a with
  | [] -> a
  | (s, instantiate) :: _ -> instantiate (fst s.relations)

let first_instance t typ = (first_attr t.accepted (unnamed_attribute typ)).domain

let offered_columns t name =
  match List.find_opt (fun s -> String.equal s.name name) t.accepted.source_parameters with
  | None -> []
  | Some { relations = (first, others); _ } ->
    List.filter (fun (a : attr) -> List.for_all (fun r -> Schema.exists r.columns a.name) others) first.columns

let run ~evaluate ~schema ~vars ~demands =
  let names = unique_by ~key:(fun (source_parameter : string located) -> source_parameter.value) (source_parameter_occurrences vars) in
  match names with
  | [] -> None
  | _ :: _ ->
    let kind_groups, value_groups =
      let merge fields groups =
        let overlaps = List.exists (fun c -> List.exists (Type.equal_row_field c) fields) in
        let touching, apart = List.partition overlaps groups in
        List.sort_uniq Type.compare_row_field (fields @ List.concat touching) :: apart
      in
      List.fold_left (fun ((kinds, values) as groups) -> function
        | Has _ | Lacks _ -> groups
        | Fits { kinds = operands; order; column = _ } ->
          let fields = List.filter_map Type.row_field_of_kind operands in
          merge fields kinds, (match order with Comparable -> values | Upper_bound | Lower_bound -> merge fields values))
        ([], []) demands
    in
    let coupled =
      List.filter_map (function
        | (key : Type.row_field) :: rest as fields
          when not (List.for_all (of_source_parameter key.source_parameter) rest) ->
          Some (key, fields)
        | [] | _ :: _ -> None)
        (List.sort ~cmp:[%ord: Type.row_field list] kind_groups)
    in

    let prepared =
      let rec own_params acc = function
        | [] -> Ok (List.rev acc)
        | Single (({ id = { value = Some name; _ }; _ } as param), meta) :: rest ->
          own_params ({ name; param; meta } :: acc) rest
        | SourceParameter _ :: _ -> Error "contains a source parameter itself"
        | (Single _ | SingleIn _ | ChoiceIn _ | Choice _ | DynamicSelect _ | DynamicSelectJoin _ | TupleList _
          | OptionActionChoice _ | SharedVarsGroup _) :: _ ->
          Error "has unsupported parameters; source parameters require simple named @params"
      in
      let query (entry : Shared_queries.entry) =
        match Props.substs entry.props, Props.dynamic_select entry.props with
        | _ :: _, _ -> Error "uses subst, its SQL is not known statically"
        | [], Some (Props.Only | Both) -> Error "uses dynamic_select, its columns are not fixed"
        | [], (Some Off | None) ->
          match evaluate entry.select with
          | Error exn -> Error ("does not compile on its own: " ^ Parser_utils.message_of_exn exn)
          | Ok (columns, vars) ->
            if Schema.is_unique columns then Result.map (fun params -> columns, params) (own_params [] vars)
            else Error "has several columns of one name"
      in
      List.rev_map (fun (name, columns) -> Table name, Ok (columns, [])) (Tables.all ())
      @ List.map (fun (entry : Shared_queries.entry) -> Query { name = entry.name; sql = entry.sql }, query entry)
          (Shared_queries.entries ())
    in

    let source_parameters =
      List.map (fun (source_parameter : string located) ->
        let mine = of_source_parameter source_parameter.value in
        let demands =
          List.filter (function Has { column; _ } | Lacks column | Fits { column; _ } -> mine column) demands in
        let required =
          List.filter_map (function Has { column; pos } -> Some (pos, column.column) | Lacks _ | Fits _ -> None) demands
          |> List.stable_sort (fun (a, _) (b, _) -> Pos.compare a b)
          |> List.map snd |> unique_by ~key:Fun.id
        in
        let coupled =
          List.filter_map (fun (key, fields) ->
            match List.filter mine fields with
            | first :: rest -> Some (key, first, rest)
            | [] -> None)
            coupled
        in
        let fit candidate (columns, own_params) =
          try
            List.iter (fun name -> ignore (Schema.find columns name : attr)) required;
            let value (field : Type.row_field) = value_domain (Schema.find columns field.column) in
            let has_kind expected field =
              match Kind_class.of_type (value field) with
              | Some actual -> Kind_class.equal expected actual
              | None -> false
            in
            let check = function
              | Has _ -> ()
              | Lacks column ->
                if Schema.exists columns column.column then fail "duplicate attribute : %s" column.column
              | Fits { column; order; kinds } ->
                let unified =
                  List.filter_map (fun kind ->
                    match Type.row_field_of_kind kind with
                    | Some field -> if mine field then Some (value field) else None
                    | None -> Some (Type.depends kind))
                    kinds
                in
                let common =
                  match order with
                  | Comparable | Lower_bound -> Type.common_subtype unified
                  | Upper_bound -> Type.common_supertype unified
                in
                let compatible =
                  match order with
                  | Comparable -> Option.is_some common
                  | Upper_bound | Lower_bound ->
                    match Stdlib.Option.bind common Kind_class.of_type with
                    | None -> false
                    | Some kind -> has_kind kind column
                in
                if not compatible then
                  fail "column %s does not unify, as %s%s" column.column
                    (String.concat ", " (List.map (fun (typ : Type.t) -> Type.show_kind typ.t) unified))
                    (match order with
                     | Comparable -> ""
                     | Upper_bound | Lower_bound -> ", into a value of its type")
            in
            let kind_shared ((key : Type.row_field), first, rest) =
              match Kind_class.of_type (value first) with
              | Some kind when List.for_all (has_kind kind) rest ->
                Coupling_kind (key, kind)
              | Some _ | None ->
                fail "gives no single SQL kind to %s.%s, compared between source parameters" key.source_parameter key.column
            in
            List.iter check demands;
            Ok { candidate; columns; own_params; couplings = List.map kind_shared coupled }
          with Schema.Error (_, reason) | Failure reason -> Error reason
        in
        let accepted, rejections = List.partition_map (fun (candidate, prepared) ->
          match Result.bind prepared (fit candidate) with
          | Ok relation -> Either.Left relation
          | Error reason -> Either.Right { rejected = candidate; reason }) prepared
        in
        match accepted with
        | [] ->
          let reasons_shown = 5 in
          failed ~at:source_parameter.pos "no relation is compatible with source parameter @%s%s" source_parameter.value
            (String.concat "" (List.map (fun r ->
              sprintf "\n  %s: %s" (Source_parameter.source_name r.rejected) r.reason)
              (List.take reasons_shown rejections)))
        | relation :: others -> { name = source_parameter.value; relations = (relation, others); rejections })
        names
    in

    let accepted = { source_parameters; value_groups } in
    let varying_by_source_parameter = Hashtbl.create (List.length source_parameters) in
    let resolve place a =
      match instantiations accepted a with
      | [] -> a
      | (s, instantiate) :: _ as owners ->
        let (first : attr) = instantiate (fst s.relations) in
        let agrees (other : attr) = Type.equal first.domain other.domain && Meta.equal first.meta other.meta in
        let agree (s, instantiate) = List.for_all (agrees $ instantiate) (fst s.relations :: snd s.relations) in
        if not (List.for_all agree owners) then
          List.iter (fun (owner, instantiate) ->
            Hashtbl.add varying_by_source_parameter owner.name (place, instantiate)) owners;
        first
    in
    let schema = List.mapi (fun i -> function
      | Attr a -> Attr { a with value = resolve (Result_column i) a.value }
      | Dynamic (id, fields) ->
        Dynamic (id, List.map (fun field -> { field with field_attr = first_attr accepted field.field_attr }) fields))
      schema
    in
    let parameter place (typ, meta) =
      let (a : attr) = resolve place (unnamed_attribute ~meta typ) in
      a.domain, a.meta
    in
    let rec resolve_var = function
      | Single (p, meta) ->
        let place = match p.id.value with
          | Some name -> Named_parameter name
          | None -> Other_parameter (Anonymous p.id.pos)
        in
        let typ, meta = parameter place (p.typ, meta) in
        Single ({ p with typ }, meta)
      | SingleIn (p, meta) ->
        let typ, meta = parameter (Other_parameter (List_element (p.id.pos, 0))) (p.typ, meta) in
        SingleIn ({ p with typ }, meta)
      | TupleList (id, Where_in ({ value = (types, kind); _ } as located)) ->
        let types = List.mapi (fun i -> parameter (Other_parameter (List_element (id.pos, i)))) types in
        TupleList (id, Where_in { located with value = (types, kind) })
      | TupleList (_, (Insertion _ | ValueRows _)) | ChoiceIn _ | Choice _ | DynamicSelect _ | DynamicSelectJoin _
      | OptionActionChoice _ | SharedVarsGroup _ | SourceParameter _ as v -> map_sub_vars (List.map resolve_var) v
    in
    let vars = List.map resolve_var vars in
    let source_parameter s : Source_parameter.t =
      let _, mine =
        List.fold_left (fun ((seen, mine) as kept) ((place, _) as variation) ->
          match place with
          | Named_parameter name when String_set.mem name seen -> kept
          | Named_parameter name -> String_set.add name seen, variation :: mine
          | Result_column _ | Other_parameter _ -> seen, variation :: mine)
          (String_set.empty, []) (Hashtbl.find_all varying_by_source_parameter s.name)
      in
      let instance (relation : relation) : instance =
        let evidence, parameter_variations =
          List.fold_right (fun (place, instantiate) (evidence, parameter_variations) ->
            let (a : attr) = instantiate relation in
            match place with
            | Result_column i -> Column_type (i, a) :: evidence, parameter_variations
            | Named_parameter name -> Parameter_type (name, (a.domain, a.meta)) :: evidence, parameter_variations
            | Other_parameter occurrence ->
              evidence, { occurrence; domain = a.domain; meta = a.meta } :: parameter_variations)
            mine (relation.couplings, [])
        in
        { candidate = relation.candidate; own_params = relation.own_params; evidence; parameter_variations }
      in
      { name = s.name;
        instances = (instance (fst s.relations), List.map instance (snd s.relations));
        rejections = s.rejections }
    in
    Some { schema; vars; source_parameters = List.map source_parameter source_parameters; accepted }
