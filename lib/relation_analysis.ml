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
          | Fits { column; order = Upper_bound | Lower_bound; kinds = _ } ->
            unsupported ~at:slot.pos "a value made of column %s of a relation slot and of something else is not supported yet"
              column.column
          | Lacks _ | Fits { order = Comparable; _ } as demand -> Either.Right demand)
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
        | Fits { column; order = Comparable | Upper_bound | Lower_bound; kinds } ->
          (* the kinds are unified as they are with a column of a table *)
          let unified =
            List.map (function
              | Type.Row_field field -> value field
              | kind -> Type.depends kind)
              kinds
          in
          if Option.is_none (Type.common_subtype unified) then
            fail "column %s does not unify, as %s" column.column
              (String.concat ", " (List.map (fun (typ : Type.t) -> Type.show_kind typ.t) unified))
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
    (* the types of the statement have to be the same whatever relation is chosen *)
    let same_for_all ~at ~what (a : attr) =
      let chosen = instantiate relation a in
      if List.for_all (fun other -> [%eq: Type.t * Meta.t] ((instantiate other a).domain, (instantiate other a).meta) (chosen.domain, chosen.meta)) others
      then chosen
      else unsupported ~at "the type of %s depends on the relation chosen for @%s, not supported yet" what (Name.to_string slot.value)
    in
    let rec same_for_all_vars vars =
      let typed ~at ~what (typ, meta) = let a = same_for_all ~at ~what (unnamed_attribute ~meta typ) in a.domain, a.meta in
      let param ((p : Type.t param), meta) =
        let (typ, meta) = typed ~at:p.id.pos ~what:(Option.map_default (sprintf "parameter @%s") "this parameter" p.id.value) (p.typ, meta) in
        { p with typ }, meta
      in
      List.map (function
        | Single (p, meta) -> let (p, meta) = param (p, meta) in Single (p, meta)
        | SingleIn (p, meta) -> let (p, meta) = param (p, meta) in SingleIn (p, meta)
        | TupleList (id, Where_in ({ value = (types, kind); _ } as located)) ->
          TupleList (id, Where_in { located with value = (List.map (typed ~at:id.pos ~what:"the values of this list") types, kind) })
        | TupleList (_, (Insertion _ | ValueRows _)) | ChoiceIn _ | Choice _ | DynamicSelect _ | DynamicSelectJoin _
        | OptionActionChoice _ | SharedVarsGroup _ | RelationSlot _ as v -> map_sub_vars same_for_all_vars v)
        vars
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
              | Attr a -> Attr { a with value = same_for_all ~at:a.pos ~what:(sprintf "column %s" a.value.name) a.value }
              | Dynamic _ as dynamic -> dynamic)
              evaluation.schema;
          vars = same_for_all_vars evaluation.vars };
      relation_slots =
        [ { name = slot.value;
            instances = ({ candidate = relation }, List.map (fun candidate -> { candidate }) others);
            rejections } ];
      scope =
        List.map (fun ((t : table_name), columns) ->
          t,
          Option.default columns
            (List.find_map (fun ((alias : table_name), common) ->
              if String.equal alias.tn t.tn then Some common else None)
              offered));
      first_instance = (fun typ -> (instantiate relation (unnamed_attribute typ)).domain) }
