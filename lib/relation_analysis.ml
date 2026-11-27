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
  uses : Relation_slot.use list;
}

type 'statement t = {
  evaluation : 'statement evaluation;
  relation_slots : Relation_slot.t list;
  scope : Sql.table list -> Sql.table list;
}

type place =
  | Result_column of int
  | Named_parameter of string
  | Unnamed_parameter of Pos.t
  | List_values of param_id
  | Tuple_values of Pos.t * int
[@@deriving eq]

type relation = {
  candidate : Relation_candidate.t;
  columns : Sql.schema;
  own_params : own_param list;
  kind : Stmt.kind;
  typed : (place * attr) list;
  kinds : (column * kind_class) list;
}

type slot = {
  name : Name.t;
  relations : relation * relation list;
  rejections : rejection list;
}

let map1 f (x, xs) = f x, List.map f xs
let list1 (x, xs) = x :: xs

let in_order (e : _ evaluation) = List.stable_sort (fun (a : use) (b : use) -> Pos.compare a.pos b.pos) e.uses

let expectations uses = List.concat_map (fun (u : use) -> List.rev_map (fun kind -> u.column, kind) u.expected) uses

let run ~evaluate select ((first : Name.t located), others) =
  let (uses, baseline) =
    match evaluate Open select, others with
    | Ok e, _ -> let uses = in_order e in uses, expectations uses
    | Error _, [] -> [], []
    | Error exn, _ :: _ ->
      failed ~at:(match exn with At (pos, _) -> pos | _ -> first.pos)
        "with several relation slots the statement has to type-check before any relation is chosen: %s"
        (Parser_utils.message_of_exn exn)
  in
  let prepare (candidate : Relation_candidate.t) =
    match candidate.origin with
    | Table (_, columns) -> Ok (columns, [])
    | Query entry ->
      match Props.substs entry.props, Props.dynamic_select entry.props, in_select entry.select with
      | _ :: _, _, _ -> Error "uses subst, its SQL is not known statically"
      | [], Some (Props.Only | Both), _ -> Error "uses dynamic_select, its columns are not fixed"
      | [], (Some Off | None), _ :: _ -> Error "contains a relation slot itself"
      | [], (Some Off | None), [] ->
        match evaluate Open entry.select with
        | Error exn | exception (At (_, Unsupported _) as exn) ->
          Error ("does not compile on its own: " ^ Parser_utils.message_of_exn exn)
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
  let typed_of (e : _ evaluation) =
    let (named, others) =
      List.partition_map identity (List.concat_map (function
        | Single ({ id = { value = Some name; _ }; typ }, meta) -> [ Either.Left (name, unnamed_attribute ~meta typ) ]
        | Single ({ id = { value = None; pos }; typ }, meta) ->
          [ Either.Right (Unnamed_parameter pos, unnamed_attribute ~meta typ) ]
        | SingleIn ({ id; typ }, meta) -> [ Either.Right (List_values id, unnamed_attribute ~meta typ) ]
        | TupleList (id, Where_in { value = (types, _); _ }) ->
          List.mapi (fun n (typ, meta) -> Either.Right (Tuple_values (id.pos, n), unnamed_attribute ~meta typ)) types
        | TupleList (_, (Insertion _ | ValueRows _)) | ChoiceIn _ | Choice _ | DynamicSelect _ | DynamicSelectJoin _
        | OptionActionChoice _ | SharedVarsGroup _ | RelationSlot _ -> [])
        (all_vars e.vars))
    in
    List.mapi (fun i a -> Result_column i, a) (schema_of_columns e.schema)
    @ List.map (fun (name, a) -> Named_parameter name, a) (unique_by ~equal:String.equal ~hash:Hashtbl.hash ~key:fst named)
    @ others
  in
  let prepared =
    match Relation_candidate.all () with
    | Ok candidates -> List.map (fun candidate -> candidate, prepare candidate) candidates
    | Error e -> failed ~at:first.pos "%s" (Relation_candidate.show_error e)
  in
  let bind (slot : Name.t located) =
    slot,
    List.map (fun (candidate, prepared) ->
      candidate,
      Result.bind prepared (fun (columns, own_params) ->
        match
          List.iter (fun (u : use) ->
            if Name.equal u.column.slot slot.value then ignore (Schema.find columns u.column.column : attr)) uses
        with
        | exception Schema.Error (_, reason) -> Error reason
        | () ->
          Result.map (fun (bound : _ evaluation) ->
            { candidate; columns; own_params; kind = bound.kind; typed = typed_of bound;
              kinds =
                List.filter_map (fun (a : attr) ->
                  Option.map (fun kind -> ({ slot = slot.value; column = a.name } : column), kind) (kind_class a.domain))
                  columns
                @ List.fold_left (fun rest known -> List.remove_if ([%eq: column * kind_class] known) rest)
                    (expectations (in_order bound)) baseline })
            (Result.map_error Parser_utils.message_of_exn (evaluate (Bound (slot.value, columns)) select))))
      prepared
  in
  let bound = map1 bind (first, others) in
  let expected ((slot : Name.t located), outcomes) =
    List.concat_map (fun (_, outcome) ->
      Result.fold outcome ~error:(const [])
        ~ok:(fun r ->
          List.filter_map (fun ((c : column), _) -> if Name.equal c.slot slot.value then None else Some c) r.kinds))
      outcomes
  in
  let unique_columns ~key = unique_by ~equal:equal_column ~hash:hash_column ~key in
  let shared = unique_columns ~key:identity (List.concat_map expected (list1 bound)) in
  let choose ((slot : Name.t located), outcomes) =
    let foreign = expected (slot, outcomes) in
    let keys = List.filter (fun (c : column) -> Name.equal c.slot slot.value || List.exists (equal_column c) foreign) shared in
    let couple r =
      match
        List.partition_map (fun key ->
          match
            List.unique ~cmp:equal_kind_class
              (List.filter_map (fun (c, kind) -> if equal_column c key then Some kind else None) r.kinds)
          with
          | [ kind ] -> Either.Left (key, kind)
          | [] | _ :: _ :: _ -> Either.Right key)
          keys
      with
      | kinds, [] -> Ok { r with kinds }
      | _, (key : column) :: _ ->
        Error (sprintf "gives no single SQL kind to %s.%s, compared between relation slots"
          (Name.to_string key.slot) key.column)
    in
    match
      List.partition_map (fun (candidate, outcome) ->
        match Result.bind outcome couple with
        | Ok relation -> Either.Left relation
        | Error reason -> Either.Right { rejected = candidate; reason })
        outcomes
    with
    | [], rejections ->
      let reasons_shown = 5 in
      failed ~at:slot.pos "no relation is compatible with relation slot @%s%s" (Name.to_string slot.value)
        (String.concat "" (List.map (fun r ->
          sprintf "\n  %s: %s" (Relation_candidate.source_name r.rejected) r.reason)
          (List.take reasons_shown rejections)))
    | relation :: others, rejections -> { name = slot.value; relations = (relation, others); rejections }
  in
  let rec merge_keys slots =
    let relations = List.concat_map (fun s -> list1 s.relations) (list1 slots) in
    let keys = unique_columns ~key:identity (List.concat_map (fun r -> List.map fst r.kinds) relations) in
    let kind_of r key = List.find_map (fun (k, kind) -> if equal_column k key then Some kind else None) r.kinds in
    let same k1 k2 =
      let both =
        List.filter_map (fun r ->
          match kind_of r k1, kind_of r k2 with
          | Some c1, Some c2 -> Some (equal_kind_class c1 c2)
          | Some _, None | None, (Some _ | None) -> None)
          relations
      in
      both <> [] && List.for_all identity both
    in
    match
      List.find_map (fun k1 ->
        List.find_map (fun k2 -> if compare_column k1 k2 < 0 && same k1 k2 then Some (k1, k2) else None) keys) keys
    with
    | None -> slots
    | Some (kept, dropped) ->
      merge_keys (map1 (fun s ->
        { s with
          relations =
            map1 (fun r ->
              { r with
                kinds =
                  unique_columns ~key:fst
                    (List.map (fun (k, kind) -> (if equal_column k dropped then kept else k), kind) r.kinds) })
              s.relations })
        slots)
  in
  let slots = merge_keys (map1 choose bound) in
  let all = list1 slots in
  let relations = List.concat_map (fun s -> list1 s.relations) all in
  let base = fst (fst slots).relations in
  let evaluation = Result.fold ~ok:identity ~error:raise (evaluate (Bound (first.value, base.columns)) select) in
  let (dependent, fixed) =
    let differ types = List.compare_length_with (List.unique ~cmp:[%eq: Type.t * Meta.t] types) 1 > 0 in
    let definite (t, _) = not (Type.is_any t) in
    List.partition_map identity (List.concat_map (fun (place, _) ->
      let by_slot =
        List.map (fun s ->
          s.name,
          List.filter_map (fun r ->
            List.find_map (fun (p, (a : attr)) -> if equal_place p place then Some (a.domain, a.meta) else None) r.typed)
            (list1 s.relations))
          all
      in
      match List.filter definite (List.concat_map snd by_slot) with
      | [] -> []
      | typed :: _ as known when not (differ known || List.exists (fun (_, types) -> differ types) by_slot) ->
        begin match place with
        | Result_column i -> [ Either.Right (Column i, typed) ]
        | Named_parameter name | List_values { value = Some name; _ } -> [ Either.Right (Parameter name, typed) ]
        | Unnamed_parameter _ | List_values { value = None; _ } | Tuple_values _ -> []
        end
      | _ :: _ ->
        let index =
          match place with
          | Result_column i -> Column i
          | Named_parameter name -> Parameter name
          | Unnamed_parameter pos -> unsupported ~at:pos "name this parameter, its type depends on a relation slot"
          | List_values { pos; _ } | Tuple_values (pos, _) ->
            unsupported ~at:pos "the type of the values of this list depends on a relation slot, not supported yet"
        in
        List.filter_map (fun (name, types) ->
          if differ types || List.for_all definite types then Some (Either.Left (name, index)) else None)
          by_slot)
      base.typed)
  in
  let relation_slot s : Relation_slot.t =
    let owns index = List.exists ([%eq: Name.t * index] (s.name, index)) dependent in
    let instance r : instance =
      { candidate = r.candidate;
        own_params = r.own_params;
        evidence =
          List.filter_map (fun (place, (a : attr)) ->
            match place with
            | Result_column i when owns (Column i) -> Some (Column_type (i, a))
            | Named_parameter name when owns (Parameter name) -> Some (Parameter_type (name, (a.domain, a.meta)))
            | Result_column _ | Named_parameter _ | Unnamed_parameter _ | List_values _ | Tuple_values _ -> None)
            r.typed
          @ List.map (fun (key, kind) -> Coupling_kind (key, kind)) r.kinds }
    in
    { name = s.name; instances = map1 instance s.relations; rejections = s.rejections }
  in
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
  let fixed_type index = List.find_map (fun (i, typed) -> if equal_index i index then Some typed else None) fixed in
  { evaluation =
      { evaluation with
        schema =
          List.mapi (fun i c ->
            match c, fixed_type (Column i) with
            | Attr a, Some (domain, meta) -> Attr { a with domain; meta }
            | Attr _, None | Dynamic _, (Some _ | None) -> c)
            evaluation.schema;
        vars =
          map_params (fun ((p : Type.t param), meta) ->
            match Stdlib.Option.bind p.id.value (fun name -> fixed_type (Parameter name)) with
            | Some (typ, meta) -> { p with typ }, meta
            | None -> p, meta)
            evaluation.vars;
        kind =
          Option.default base.kind
            (List.find_opt (fun kind -> List.exists (fun r -> Stmt.equal_kind r.kind kind) relations)
              [ Stmt.Select `Nat; Select `Zero_one ]) };
    relation_slots = List.map relation_slot all;
    scope =
      List.map (fun ((t : table_name), columns) ->
        t,
        Option.default columns
          (List.find_map (fun ((alias : table_name), common) ->
            if String.equal alias.tn t.tn then Some common else None)
            offered)) }
