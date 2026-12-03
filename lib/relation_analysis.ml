open Printf
open ExtLib
open Prelude
open Sql
open Relation_slot

type 'statement evaluation = {
  statement : 'statement;
  schema : Sql.schema_column list;
  vars : Sql.var list;
  kind : Stmt.kind;
  demands : Relation_slot.demand list;
}

type 'statement t = {
  evaluation : 'statement evaluation;
  relation_slots : Relation_slot.t list;
  scope : Sql.table list -> Sql.table list;
  first_instance : Sql.Type.t -> Sql.Type.t;
}

type relation = {
  candidate : Relation_candidate.t;
  columns : Sql.schema;
  own_params : own_param list;
  kinds : (Type.row_field * kind_class) list;
}

type slot = {
  name : Name.t;
  relations : relation * relation list;
  rejections : rejection list;
}

let map1 f (x, xs) = f x, List.map f xs
let list1 (x, xs) = x :: xs

let run ~evaluate select =
  let evaluation = Result.fold ~ok:identity ~error:raise (evaluate select) in
  (* the slots of a statement, in the order they are first referenced *)
  let slots_of vars =
    unique_by ~key:(fun (slot : Name.t located) -> Name.to_string slot.value)
      (List.stable_sort (fun (a : _ located) (b : _ located) -> Pos.compare a.pos b.pos)
        (List.filter_map (function
          | RelationSlot { id; alias = _ } -> Option.map (fun name -> { id with value = name }) (Name.of_param_id id)
          | Single _ | SingleIn _ | ChoiceIn _ | Choice _ | DynamicSelect _ | DynamicSelectJoin _ | TupleList _
          | OptionActionChoice _ | SharedVarsGroup _ -> None)
          (all_vars vars)))
  in
  match slots_of evaluation.vars with
  | [] -> { evaluation; relation_slots = []; scope = identity; first_instance = identity }
  | first :: others ->
    let of_slot (slot : Name.t) (field : Type.row_field) = String.equal field.slot (Name.to_string slot) in
    let kind_field (typ : Type.t) = match typ.t with Row_field field -> Some field | _ -> None in
    let nullable_fields (typ : Type.t) =
      match typ.nullability with
      | Nullable_as fields -> fields
      | Nullable | Strict | Depends -> []
    in

    (* Columns unified with each other: all of them, or those making one value *)
    let unified how =
      List.fold_left (fun classes demand ->
        match how, demand with
        | `Compared, Fits { column; order = Comparable | Upper_bound | Lower_bound; kinds }
        | `One_value, Fits { column; order = Upper_bound | Lower_bound; kinds } ->
          let fields = column :: List.filter_map (fun kind -> kind_field (Type.depends kind)) kinds in
          let (touching, apart) =
            List.partition (List.exists (fun c -> List.exists (Type.equal_row_field c) fields)) classes
          in
          List.sort_uniq Type.compare_row_field (fields @ List.concat touching) :: apart
        | (`Compared | `One_value), (Has _ | Lacks _ | Fits _) -> classes)
        [] evaluation.demands
    in
    (* of several slots: these share the SQL kind of the columns *)
    let coupled =
      List.sort ~cmp:[%ord: Type.row_field list]
        (List.filter (fun fields ->
          List.compare_length_with (List.unique ~cmp:String.equal (List.map (fun (f : Type.row_field) -> f.slot) fields)) 1 > 0)
          (unified `Compared))
    in
    (* making one value: these are of one type *)
    let of_one_type =
      let united = unified `One_value in
      fun field -> Option.default [ field ] (List.find_opt (List.exists (Type.equal_row_field field)) united)
    in

    (* The relations loaded: tables, and reusable queries with parameters a value of the slot can carry *)
    let prepared =
      let prepare (candidate : Relation_candidate.t) =
        match candidate.origin with
        | Table (_, columns) -> Ok (columns, [])
        | Query entry ->
          match Props.substs entry.props, Props.dynamic_select entry.props with
          | _ :: _, _ -> Error "uses subst, its SQL is not known statically"
          | [], Some (Props.Only | Both) -> Error "uses dynamic_select, its columns are not fixed"
          | [], (Some Off | None) ->
            match evaluate entry.select with
            | Error exn | exception (At (_, Unsupported _) as exn) ->
              Error ("does not compile on its own: " ^ Parser_utils.message_of_exn exn)
            | Ok { vars; _ } when slots_of vars <> [] -> Error "contains a relation slot itself"
            | Ok { schema; vars; _ } ->
              let columns = schema_of_columns schema in
              let own_params =
                List.filter_map (function
                  | Single (({ id = { value = Some name; _ };
                               typ = { t = Int | UInt64 | Text | StringLiteral _ | Json_path | One_or_all | Blob | Float
                                         | FloatingLiteral _ | Decimal _ | Bool | Datetime | Json | Any; _ } } as param), meta)
                    when Option.is_some (Meta.find_opt meta "module") || Option.is_none (Meta.find_opt meta "set_param") ->
                    Some ({ name; param; meta } : own_param)
                  | Single _ | SingleIn _ | ChoiceIn _ | Choice _ | DynamicSelect _ | DynamicSelectJoin _ | TupleList _
                  | OptionActionChoice _ | SharedVarsGroup _ | RelationSlot _ -> None)
                  vars
              in
              if not (Schema.is_unique columns) then Error "has several columns of one name"
              else if List.compare_lengths own_params vars <> 0 then
                Error
                  "has parameters other than named @params of built-in or module= types, not supported for relation slots yet"
              else Ok (columns, own_params)
      in
      match Relation_candidate.all () with
      | Ok candidates -> List.map (fun candidate -> candidate, prepare candidate) candidates
      | Error e -> failed ~at:first.pos "%s" (Relation_candidate.show_error e)
    in

    (* A relation fits a slot when it meets everything asked of the slot: the columns first, as they are referenced *)
    let asked =
      let (has, others) =
        List.partition_map (function
          | Has { pos; _ } as demand -> Either.Left (pos, demand)
          | Lacks _ | Fits _ as demand -> Either.Right demand)
          evaluation.demands
      in
      List.map snd (List.stable_sort (fun (a, _) (b, _) -> Pos.compare a b) has) @ others
    in
    let fit (slot : Name.t located) (columns, own_params) =
      let mine = of_slot slot.value in
      let value (field : Type.row_field) = value_domain (Schema.find columns field.column) in
      (* the kinds are unified as they are with a column of a table, those of the columns of other slots left out:
         the slots share the SQL kind of these *)
      let fits order (column : Type.row_field) kinds =
        let unified =
          List.filter_map (function
            | Type.Row_field field -> if mine field then Some (value field) else None
            | kind -> Some (Type.depends kind))
            kinds
        in
        let of_value common =
          match Option.map kind_class (common unified), kind_class (value column) with
          | Some (Some value), Some own -> equal_kind_class value own
          | (Some _ | None), (Some _ | None) -> false
        in
        let fits =
          match order with
          | Comparable -> Option.is_some (Type.common_subtype unified)
          | Upper_bound -> of_value Type.common_supertype
          | Lower_bound -> of_value Type.common_subtype
        in
        if not fits then
          fail "column %s does not unify, as %s%s" column.column
            (String.concat ", " (List.map (fun (typ : Type.t) -> Type.show_kind typ.t) unified))
            (match order with
             | Comparable -> ""
             | Upper_bound | Lower_bound -> ", into a value of its type")
      in
      let meets = function
        | Has { column; pos = _ } when mine column -> ignore (value column : Type.t)
        | Lacks column when mine column -> if Schema.exists columns column.column then fail "duplicate attribute : %s" column.column
        | Fits { column; order; kinds } when mine column -> fits order column kinds
        | Has _ | Lacks _ | Fits _ -> ()
      in
      let kind_shared (fields : Type.row_field list) =
        match fields, List.unique ~cmp:[%eq: kind_class option] (List.map (fun f -> kind_class (value f)) (List.filter mine fields)) with
        | _, [] | [], _ :: _ -> None
        | key :: _, [ Some kind ] -> Some (key, kind)
        | key :: _, ([ None ] | _ :: _ :: _) ->
          fail "gives no single SQL kind to %s.%s, compared between relation slots" key.slot key.column
      in
      match List.iter meets asked; List.filter_map kind_shared coupled with
      | kinds -> Ok (columns, own_params, kinds)
      | exception (Schema.Error (_, reason) | Failure reason) -> Error reason
    in
    let slots =
      map1 (fun (slot : Name.t located) ->
        match
          List.partition_map (fun (candidate, prepared) ->
            match Result.bind prepared (fit slot) with
            | Ok (columns, own_params, kinds) -> Either.Left { candidate; columns; own_params; kinds }
            | Error reason -> Either.Right { rejected = candidate; reason })
            prepared
        with
        | [], rejections ->
          let reasons_shown = 5 in
          failed ~at:slot.pos "no relation is compatible with relation slot @%s%s" (Name.to_string slot.value)
            (String.concat "" (List.map (fun r ->
              sprintf "\n  %s: %s" (Relation_candidate.source_name r.rejected) r.reason)
              (List.take reasons_shown rejections)))
        | relation :: others, rejections -> { name = slot.value; relations = (relation, others); rejections })
        (first, others)
    in
    let all = list1 slots in

    (* A type of the statement is decided by the slots of its kind, or of its nullability when the kind is known *)
    let deciding (domain : Type.t) =
      let fields = Option.map_default of_one_type (nullable_fields domain) (kind_field domain) in
      List.filter (fun s -> List.exists (of_slot s.name) fields) all
    in
    let instantiate ~deciding s relation (a : attr) =
      let mine = of_slot s.name in
      let column (field : Type.row_field) = Schema.find relation.columns field.column in
      let (t, meta) =
        match kind_field a.domain with
        | None -> a.domain.t, a.meta
        | Some field ->
          match List.find_opt mine (of_one_type field) with
          | Some own ->
            (* as the metadata of a column of a table meets that of what the column is unified with *)
            let attr = column own in
            (value_domain attr).t, Meta.of_option (Meta.common (Meta.declared attr.meta) (Meta.declared a.meta))
          | None -> Type.uninstantiated_row_field field
      in
      let nullability =
        match nullable_fields a.domain with
        | [] -> a.domain.nullability
        | fields ->
          (* every slot tells whether its own columns are NULL: where they all do, they have to tell the same *)
          let told_by_all =
            List.for_all (fun owner -> List.exists (of_slot owner.name) fields) deciding
            && List.for_all (fun field -> List.exists (fun owner -> of_slot owner.name field) deciding) fields
          in
          if told_by_all && List.for_all (fun field -> Type.is_strict (value_domain (column field))) (List.filter mine fields)
          then Type.Strict
          else Nullable
      in
      { a with domain = { t; nullability }; meta }
    in
    (* the statement as it is with the first relation of every slot *)
    let first_instance (a : attr) =
      match deciding a.domain with
      | [] -> a
      | s :: _ as deciding -> instantiate ~deciding s (fst s.relations) a
    in
    let rec first_instance_vars vars =
      let typed (typ, meta) = let a = first_instance (unnamed_attribute ~meta typ) in a.domain, a.meta in
      let param ((p : Type.t param), meta) = let (typ, meta) = typed (p.typ, meta) in { p with typ }, meta in
      List.map (function
        | Single (p, meta) -> let (p, meta) = param (p, meta) in Single (p, meta)
        | SingleIn (p, meta) -> let (p, meta) = param (p, meta) in SingleIn (p, meta)
        | TupleList (id, Where_in ({ value = (types, kind); _ } as located)) ->
          TupleList (id, Where_in { located with value = (List.map typed types, kind) })
        | TupleList (_, (Insertion _ | ValueRows _)) | ChoiceIn _ | Choice _ | DynamicSelect _ | DynamicSelectJoin _
        | OptionActionChoice _ | SharedVarsGroup _ | RelationSlot _ as v -> map_sub_vars first_instance_vars v)
        vars
    in

    (* A type the relations do not agree on is an index of the slots deciding it: a result column or a named parameter *)
    let dependent =
      let unnamed pos = Error (pos, "name this parameter, its type depends on a relation slot") in
      let listed pos = Error (pos, "the type of the values of this list depends on a relation slot, not supported yet") in
      let typed =
        List.mapi (fun i a -> Ok (Column i), a) (schema_of_columns evaluation.schema)
        @ List.concat_map (function
            | Single ({ id = { value = Some name; _ }; typ }, meta) -> [ Ok (Parameter name), unnamed_attribute ~meta typ ]
            | Single ({ id = { value = None; pos }; typ }, meta) -> [ unnamed pos, unnamed_attribute ~meta typ ]
            | SingleIn ({ id; typ }, meta) -> [ listed id.pos, unnamed_attribute ~meta typ ]
            | TupleList (id, Where_in { value = (types, _); _ }) ->
              List.map (fun (typ, meta) -> listed id.pos, unnamed_attribute ~meta typ) types
            | TupleList (_, (Insertion _ | ValueRows _)) | ChoiceIn _ | Choice _ | DynamicSelect _ | DynamicSelectJoin _
            | OptionActionChoice _ | SharedVarsGroup _ | RelationSlot _ -> [])
            (all_vars evaluation.vars)
      in
      List.unique ~cmp:(fun (i, _, _) (j, _, _) -> equal_index i j)
        (List.filter_map (fun (place, (a : attr)) ->
          let deciding = deciding a.domain in
          let instances =
            List.concat_map (fun s ->
              List.map (fun relation -> let a = instantiate ~deciding s relation a in a.domain, a.meta) (list1 s.relations))
              deciding
          in
          match List.unique ~cmp:[%eq: Type.t * Meta.t] instances, place with
          | ([] | [ _ ]), (Ok _ | Error _) -> None
          | _ :: _ :: _, Ok index -> Some (index, deciding, a)
          | _ :: _ :: _, Error (pos, reason) -> unsupported ~at:pos "%s" reason)
          typed)
    in
    let relation_slot s : Relation_slot.t =
      let instance relation : instance =
        { candidate = relation.candidate;
          own_params = relation.own_params;
          evidence =
            List.filter_map (fun (index, deciding, a) ->
              if List.exists (fun owner -> Name.equal owner.name s.name) deciding then
                let a = instantiate ~deciding s relation a in
                match index with
                | Column i -> Some (Column_type (i, a))
                | Parameter name -> Some (Parameter_type (name, (a.domain, a.meta)))
                | Coupling _ -> None
              else None)
              dependent
            @ List.map (fun (key, kind) -> Coupling_kind (key, kind)) relation.kinds }
      in
      { name = s.name; instances = map1 instance s.relations; rejections = s.rejections }
    in
    (* the columns every relation of a slot has, under the alias of the slot *)
    let offered =
      List.filter_map (function
        | RelationSlot { id; alias } ->
          Option.map (fun s ->
            let (relation, others) = s.relations in
            alias,
            List.filter (fun (a : attr) -> List.for_all (fun r -> Schema.exists r.columns a.name) others) relation.columns)
            (List.find_opt (fun s -> Option.map_default (Name.equal s.name) false (Name.of_param_id id)) all)
        | Single _ | SingleIn _ | ChoiceIn _ | Choice _ | DynamicSelect _ | DynamicSelectJoin _ | TupleList _
        | OptionActionChoice _ | SharedVarsGroup _ -> None)
        (all_vars evaluation.vars)
    in
    { evaluation =
        { evaluation with
          schema =
            List.map (function
              | Attr a -> Attr (first_instance a)
              | Dynamic _ as dynamic -> dynamic)
              evaluation.schema;
          vars = first_instance_vars evaluation.vars };
      relation_slots = List.map relation_slot all;
      scope =
        List.map (fun ((t : table_name), columns) ->
          t,
          Option.default columns
            (List.find_map (fun ((alias : table_name), common) ->
              if String.equal alias.tn t.tn then Some common else None)
              offered));
      first_instance = (fun typ -> (first_instance (unnamed_attribute typ)).domain) }
