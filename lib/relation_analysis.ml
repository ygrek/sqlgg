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

let run ~evaluate select =
  let evaluation = Result.fold ~ok:identity ~error:raise (evaluate select) in
  (* the slots of a statement, in the order they are first referenced *)
  let slots =
    unique_by ~key:(fun (slot : Name.t located) -> Name.to_string slot.value)
      (List.stable_sort (fun (a : _ located) (b : _ located) -> Pos.compare a.pos b.pos)
        (List.filter_map (function
          | RelationSlot { id; alias = _ } -> Option.map (fun name -> { id with value = name }) (Name.of_param_id id)
          | Single _ | SingleIn _ | ChoiceIn _ | Choice _ | DynamicSelect _ | DynamicSelectJoin _ | TupleList _
          | OptionActionChoice _ | SharedVarsGroup _ -> None)
          (all_vars evaluation.vars)))
  in
  match slots with
  | [] -> { evaluation; relation_slots = []; scope = identity; first_instance = identity }
  | _ :: (second : Name.t located) :: _ ->
    unsupported ~at:second.pos "several relation slots in one statement are not supported yet"
  | [ slot ] ->
    (* A relation fits the slot when it meets everything asked of the slot: the columns first, as they are referenced *)
    let asked =
      let (has, others) =
        List.partition_map (function
          | Has { pos; _ } as demand -> Either.Left (pos, demand)
          | Lacks _ | Fits _ as demand -> Either.Right demand)
          evaluation.demands
      in
      List.map snd (List.stable_sort (fun (a, _) (b, _) -> Pos.compare a b) has) @ others
    in
    let fit (candidate : Relation_candidate.t) =
      let columns = snd candidate.table in
      let value (field : Type.row_field) = value_domain (Schema.find columns field.column) in
      let meets = function
        | Has { column; pos = _ } -> ignore (value column : Type.t)
        | Lacks column -> if Schema.exists columns column.column then fail "duplicate attribute : %s" column.column
        | Fits { column; order; kinds } ->
          (* the kinds are unified as they are with a column of a table *)
          let unified =
            List.map (function
              | Type.Row_field field -> value field
              | kind -> Type.depends kind)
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
      match List.iter meets asked with
      | () -> Either.Left candidate
      | exception (Schema.Error (_, reason) | Failure reason) -> Either.Right { rejected = candidate; reason }
    in
    let (relation, others, rejections) =
      match
        match Relation_candidate.all () with
        | Ok candidates -> List.partition_map fit candidates
        | Error e -> failed ~at:slot.pos "%s" (Relation_candidate.show_error e)
      with
      | [], rejections ->
        let reasons_shown = 5 in
        failed ~at:slot.pos "no relation is compatible with relation slot @%s%s" (Name.to_string slot.value)
          (String.concat "" (List.map (fun r ->
            sprintf "\n  %s: %s" (Relation_candidate.source_name r.rejected) r.reason)
            (List.take reasons_shown rejections)))
      | relation :: others, rejections -> relation, others, rejections
    in
    (* a type of the statement with a relation chosen *)
    let instantiate (relation : Relation_candidate.t) (a : attr) =
      let column (field : Type.row_field) = Schema.find (snd relation.table) field.column in
      let (t, meta) =
        match a.domain.t with
        | Row_field field ->
          (* as the metadata of a column of a table meets that of what the column is unified with *)
          let attr = column field in
          (value_domain attr).t, Meta.of_option (Meta.common (Meta.declared attr.meta) (Meta.declared a.meta))
        | _ -> a.domain.t, a.meta
      in
      let nullability =
        match a.domain.nullability with
        | Nullable_as fields ->
          if List.for_all (fun field -> Type.is_strict (value_domain (column field))) fields then Type.Strict else Nullable
        | Nullable | Strict | Depends as known -> known
      in
      { a with domain = { t; nullability }; meta }
    in
    (* the statement as it is with the first relation *)
    let first_instance = instantiate relation in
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

    (* A type the relations do not agree on is an index of the slot: a result column or a named parameter *)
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
      List.unique ~cmp:(fun (i, _) (j, _) -> equal_index i j)
        (List.filter_map (fun (place, (a : attr)) ->
          let instances = List.map (fun relation -> let a = instantiate relation a in a.domain, a.meta) (relation :: others) in
          match List.unique ~cmp:[%eq: Type.t * Meta.t] instances, place with
          | ([] | [ _ ]), (Ok _ | Error _) -> None
          | _ :: _ :: _, Ok index -> Some (index, a)
          | _ :: _ :: _, Error (pos, reason) -> unsupported ~at:pos "%s" reason)
          typed)
    in
    let instance relation : instance =
      { candidate = relation;
        evidence =
          List.map (fun (index, a) ->
            let a = instantiate relation a in
            match index with
            | Column i -> Column_type (i, a)
            | Parameter name -> Parameter_type (name, (a.domain, a.meta)))
            dependent }
    in
    (* the columns every relation has, under the alias of the slot *)
    let offered =
      List.filter_map (function
        | RelationSlot { alias; id = _ } ->
          Some
            (alias,
             List.filter (fun (a : attr) ->
               List.for_all (fun (other : Relation_candidate.t) -> Schema.exists (snd other.table) a.name) others)
               (snd relation.table))
        | Single _ | SingleIn _ | ChoiceIn _ | Choice _ | DynamicSelect _ | DynamicSelectJoin _ | TupleList _
        | OptionActionChoice _ | SharedVarsGroup _ -> None)
        (all_vars evaluation.vars)
    in
    { evaluation =
        { evaluation with
          schema =
            List.map (function
              | Attr a -> Attr { a with value = first_instance a.value }
              | Dynamic _ as dynamic -> dynamic)
              evaluation.schema;
          vars = first_instance_vars evaluation.vars };
      relation_slots =
        [ { name = slot.value;
            instances = (instance relation, List.map instance others);
            rejections } ];
      scope =
        List.map (fun ((t : table_name), columns) ->
          t,
          Option.default columns
            (List.find_map (fun ((alias : table_name), common) ->
              if String.equal alias.tn t.tn then Some common else None)
              offered));
      first_instance = (fun typ -> (first_instance (unnamed_attribute typ)).domain) }
