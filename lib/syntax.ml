(** SQL syntax and RA *)

open Printf
open ExtLib
open Prelude
open Sql
open Narrowing
open Jsonkit.Primitives

module Config = struct
  let debug = ref false
  (* If strict mode is not enabled, some dbs allow this. *)
  let allow_write_notnull_null = ref false
  let dynamic_select = ref false
end

type query_scope =
  | Top_level
  | Subquery
  | From_passthrough

type source_parameter_rows =
  | Every_row
  | Padded_with_nulls

type aliased_source_parameter = {
  alias : table_name;
  parameter : string;
  rows : source_parameter_rows;
}

type source_table =
  | Table_columns of Sql.table
  | Pending_source_parameter of { alias : table_name; name : string }
[@@deriving show]

let source_table_columns = function
  | Table_columns table -> table
  | Pending_source_parameter { alias; _ } -> alias, []

type env = {
  tables : source_table list;
  schema : table_name Schema.Source.t;
  (*
    1. CTEs = tables for the current statement (not keeping during whole .sql)
    2. It merges with global tables during source resolving
    3. The Tables field mostly stores aliases and forms a scheme
  *)
  ctes : Tables.table list;
  (* it is used to apply non-null comparison semantics inside WHERE expressions *)
  set_tyvar_strict: bool;
  query_has_grouping: bool;
  is_order_by: bool;
  (* Check if the current query is an UPDATE statement *)
  is_update: bool;
  insert_resolved_types: (string, Type.t) Hashtbl.t; (* for INSERT .. VALUES *)
  scope: query_scope;
  attr_refinement: Attr_refinement.t;
  local_source_parameters: aliased_source_parameter list;
  outer_source_parameters: aliased_source_parameter list;
  relation_binding: Source_parameter.binding;
}

(* Merge global tables with ctes during resolving sources in SELECT .. FROM sources, JOIN *)
module Tables_with_derived = struct
  open Tables

  let get ~env name =
    match List.find_opt (by_name name) env.ctes with
    | Some cte -> cte
    | None -> Tables.get name

  let get_from ~env name = get_from (env.ctes @ List.map source_table_columns env.tables) name
end

type enum_ctor_value_data = { ctor_name: string; pos: Pos.t; } [@@deriving show]

type select_scope = {
  pos : Pos.t;
  src_tbls : source_table list;
  cte_tables : Sql.table list;
  table_aliases : table_alias list;
} [@@deriving show]

type stmt_annotations = {
  src_tbls : source_table list;
  cte_defs : (Sql.table located * Pos.t list) list;
  table_aliases : table_alias list;
  table_defs : (table_name located * string located list) list;
  expr_types : Type.t located list;
  result_aliases : Sql.attr located list;
  select_scopes : select_scope list;
} [@@deriving show]

let no_stmt_annotations =
  { src_tbls = []; cte_defs = []; table_aliases = []; table_defs = [];
    expr_types = []; result_aliases = []; select_scopes = [] }

let merge_stmt_annotations a b = {
  src_tbls = a.src_tbls @ b.src_tbls;
  cte_defs = a.cte_defs @ b.cte_defs;
  table_aliases = a.table_aliases @ b.table_aliases;
  table_defs = a.table_defs @ b.table_defs;
  expr_types = a.expr_types @ b.expr_types;
  result_aliases = a.result_aliases @ b.result_aliases;
  select_scopes = a.select_scopes @ b.select_scopes;
}

(* expr with all name references resolved to values or "functions" *)
type res_expr =
  | ResValue of Type.t (** literal value *)
  | ResParam of Type.t param * Meta.t
  | ResSelect of Type.t * vars * stmt_annotations
  | ResInTupleList of { param_id: param_id; res_in_tuple_list: res_in_tuple_list; kind: in_or_not_in; pos: Pos.t; }
  | ResInparam of Type.t param * Meta.t
  | ResChoices of param_id * res_expr choices
  | ResInChoice of param_id * in_or_not_in * res_expr
  | ResFun of res_fun (** function kind (return type and flavor), arguments *)
  | ResOptionActions of { choice_id: param_id; res_choice: res_expr; pos: (Pos.t * Pos.t); kind: Sql.option_actions_kind }
  | ResCase of res_case located
  [@@deriving show]

and res_case = {
  case: res_expr option;
  branches: case_branch list;
  else_: res_expr option;
  result_type: Type.t option;
} [@@deriving show]

and case_branch = { when_: res_expr; then_: res_expr; } [@@deriving show]

and res_fun = { kind: Type.t func [@printer pp_func] ; parameters: res_expr list; over: Sql.over option; fn_pos: Pos.t;
  ret: Type.t option } [@@deriving show]

and res_in_tuple_list =
  ResTyped of (Type.t * Meta.t) list | Res of (res_expr * Meta.t) list [@@deriving show]

let merge_params l =
  List.fold_right
    (fun (vars, annotations) (all_vars, all_annotations) ->
      vars @ all_vars, merge_stmt_annotations annotations all_annotations)
    l ([], no_stmt_annotations)

let located_attrs_only msg =
  List.map (function
    | AttrWithSources column -> column
    | DynamicWithSources _ -> fail "%s" msg)

let attrs_only msg columns = List.map (fun column -> column.value) (located_attrs_only msg columns)

let empty_env = { query_has_grouping = false;
  tables = []; schema = [];
  set_tyvar_strict = false;
  ctes = [];
  is_order_by = false;
  is_update = false;
  insert_resolved_types = Hashtbl.create 16;
  scope = Top_level;
  attr_refinement = Attr_refinement.empty;
  local_source_parameters = [];
  outer_source_parameters = [];
  relation_binding = Outside_select;
}

let row_field (source : aliased_source_parameter) cname : Type.row_field =
  { source_parameter = source.parameter; column = cname }

let reject_source_parameters message vars =
  List.iter (fun (name : string located) -> failed ~at:name.pos "%s" message) (source_parameter_occurrences vars)

let schema_of ~env name =
  let result = Tables_with_derived.get_from ~env name in
  Schema.Source.of_schema ~sources:[fst result] (snd result)

let get_or_failwith = function `Error s -> fail "%s" s | `Ok t -> t

let values_or_all table names =
  let schema = Tables.get_schema table in
  match names with
  | Some names ->
    let req_missing =
      List.filter_map
        (fun { extra; name; _ } ->
          let open Constraints in
          if inter (of_list [Autoincrement; WithDefault; NotNull]) extra = of_list [NotNull]
            && not @@ List.mem name names then Some name
          else None
        )
        schema
    in
    begin match req_missing with
    | [] -> ()
    | fields ->
        fail "Fields: (%s) don't have a default value" (String.concat "," fields) end;
    Schema.project names schema
  | None -> schema


let list_same l =
  match l with
  | [] -> None
  | x::xs -> if List.for_all (fun y -> x = y) xs then Some x else None

let rec is_grouping = function
| Choices (p,l) ->
  begin match list_same @@ List.map (fun c -> Stdlib.Option.fold ~none:false ~some:is_grouping c.body) l with
  | None -> failed ~at:p.pos "inconsistent grouping in choice branches"
  | Some v -> v
  end
| Fun { kind ; parameters; _ } ->
  (* grouping function of zero or single parameter or function on grouping result *)
  (Sql.is_grouping kind && List.length parameters <= 1) || List.exists is_grouping parameters
| e -> List.exists is_grouping (sub_exprs e)

let is_windowing =
  expr_exists (function Sql.Fun { over; _ } -> Option.is_some over | _ -> false)

let exists_grouping columns =
  List.exists (function
    | { value = Expr ({ value; _ }, _); _ } -> is_grouping value
    | { value = (All | AllOf _); _ } -> false
  ) columns

let exists_windowing columns =
  List.exists (function
    | { value = Expr ({ value; _ }, _); _ } -> is_windowing value
    | { value = (All | AllOf _); _ } -> false
  ) columns

(* all columns from tables, without duplicates *)
(* FIXME check type of duplicates *)
let make_unique =
  List.unique ~cmp:(fun a1 a2 ->
    match Qualified_attr.named (Qualified_attr.of_attr a1), Qualified_attr.named (Qualified_attr.of_attr a2) with
    | Some k1, Some k2 -> Qualified_attr.equal k1 k2
    | None, _ | _, None -> false)

let all_columns = make_unique $ Schema.cross_all

let resolve_column ~env {cname;tname;cpos} =
  let open Schema.Source in
  let open Attr in
  let source_parameter_of_alias (alias : table_name) =
    List.find_opt (fun (source : aliased_source_parameter) -> String.equal source.alias.tn alias.tn)
      (env.local_source_parameters @ env.outer_source_parameters)
  in
  match Stdlib.Option.bind tname source_parameter_of_alias with
  | Some source ->
    let column = row_field source cname in
    Source_parameter.ask env.relation_binding (Has { column; pos = cpos });
    let nullability =
      match source.rows with
      | Every_row -> Type.Nullable_as [ column ]
      | Padded_with_nulls -> Nullable
    in
    { attr = make_attribute' cname { t = Row_field column; nullability }; sources = [ source.alias ] }
  | None ->
  let from_source =
    Stdlib.Option.bind tname (fun { tn; _ } ->
      let matches a = String.equal a.attr.name cname && List.exists (fun i -> String.equal i.tn tn) a.sources in
      List.fold_left (fun found a -> if matches a then Some a else found)
        None env.schema)
  in
  match from_source with
  | Some a -> a
  | None ->
    let t = Stdlib.Option.fold ~none:env.schema ~some:(schema_of ~env) tname in
    let error msg = raise (At (cpos, Schema.Error (to_schema t, msg ^ " : " ^ cname))) in
    let unqualified () = failed ~at:cpos "column %s of a source parameter must be qualified with its alias" cname in
    let matches =
      List.to_seq t
      |> Seq.filter (fun a -> String.equal a.attr.name cname)
    in
    match Seq.uncons matches with
    | None when Option.is_none tname && env.local_source_parameters <> [] -> unqualified ()
    | None -> error "missing attribute"
    | Some (a, rest) when Seq.is_empty rest ->
      if Option.is_none tname && List.exists (fun s -> Option.is_some (source_parameter_of_alias s)) a.sources then unqualified ();
      a
    | Some _ -> error "duplicate attribute"

let resolve_column_opt ~env col =
  match resolve_column ~env col with
  | attr -> Some attr
  | exception (Schema.Error _ | Failure _ | At (_, (Schema.Error _ | Failure _))) -> None

let as_column ~env = function
  | Sql.Column col -> resolve_column_opt ~env col.collated
  | _ -> None

let _print_env env =
  eprintfn "env: ";
  Schema.print @@ Schema.Source.to_schema env.schema;
  Tables.print stderr (List.map source_table_columns env.tables)

let update_schema_with_aliases all_schema final_schema =
  let applied = all_schema |> List.filter (fun s1 -> List.for_all Schema.Source.Attr.(fun s2 -> not (String.equal s2.attr.name s1.attr.name)) final_schema) in
  applied @ final_schema

let rec bool_choice_id = function
  | Inparam (p, _)
  | Param (p, _) -> Some p.id
  | Choices (p, _)
  | InTupleList { value = { param_id = p; _ }; _ }
  | InChoice(p, _, _) -> Some p
  | OptionActions _ -> None
  | e -> List.find_map bool_choice_id (sub_exprs e)

let dynamic_allowed env =
  !Config.dynamic_select &&
  match env.scope with
  | Top_level | From_passthrough -> true
  | Subquery -> false

let dynamic_col_param_name = "col"

let make_dynamic_select ~env columns =
  if not (dynamic_allowed env) then
    columns, []
  else
    let unique_name used base =
      if not (String_set.mem base used) then
        base
      else
        let rec aux n =
          let candidate = base ^ "_" ^ string_of_int n in
          if String_set.mem candidate used then aux (n + 1) else candidate
        in
        aux 1
    in
    let use_expanded_choices ~used ~idx ~column_pos ~schema =
      let rev_choices, used, idx =
        List.fold_left (fun (choices, used, idx) { Schema.Source.Attr.attr = { name; _ }; sources } ->
          let source = match sources with s :: _ -> Some s | [] -> None in
          let col_name = unique_name used name in
          let expr = Column { collated = { cname = name; tname = source; cpos = dummy_pos }; collation = None } in
          let choice = { ctor = { value = Some col_name; pos = column_pos }; ctor_pos = dummy_pos; body = Some expr }, column_pos in
          choice :: choices, String_set.add col_name used, idx + 1
        ) ([], used, idx) schema
      in
      (used, idx, snd column_pos), (List.rev rev_choices, [])
    in
    let (_, _, last_col_end), chunks =
      List.fold_left_map (fun (used, idx, _last_end) column ->
        match column.value with
        | Expr ({ value = e; pos = ep_start, ep_end }, alias) ->
          let default_name =
            match e with
            | Column { collated = { cname; _ }; _ } -> cname
            | _ -> dynamic_col_param_name ^ string_of_int (idx + 1)
          in
          let base_name =
            Option.map_default (fun alias -> alias.value) default_name alias
          in
          let col_name = unique_name used base_name in
          let choice =
            { ctor = { value = Some col_name; pos = (ep_start, ep_end) };
              ctor_pos = dummy_pos; body = Some e }
          in
          let aliases =
            Stdlib.Option.fold ~none:[]
              ~some:(fun alias -> [ choice.ctor, alias ])
              alias
          in
          (String_set.add col_name used, idx + 1, snd column.pos),
          ([ choice, column.pos ], aliases)
        | All ->
          use_expanded_choices ~used ~idx ~column_pos:column.pos
            ~schema:env.schema
        | AllOf t ->
          use_expanded_choices ~used ~idx ~column_pos:column.pos
            ~schema:(schema_of ~env t)
      ) (String_set.empty, 0, 0) columns
    in
    let choices_chunks, alias_chunks = List.split chunks in
    let all_choices = List.concat choices_chunks in
    let dynamic_aliases = List.concat alias_chunks in
    match all_choices with
    | [] -> columns, []
    | (_, (first_pos, _)) :: _ ->
      let outer_pos = (first_pos, last_col_end) in
      let choices = List.map fst all_choices in
      [{ value = Expr ({ value = Choices ({ value = Some dynamic_col_param_name; pos = outer_pos }, choices); pos = outer_pos }, None); pos = outer_pos }],
      dynamic_aliases

type resolved_source = {
  rsrc_schema : table_name Schema.Source.t;
  rsrc_params : vars;
  rsrc_tables : source_table list;
  rsrc_aliases : table_alias list;
  rsrc_dynamic : schema_column_with_sources list;
  rsrc_physical_table : Sql.join_source option;
  rsrc_annotations : stmt_annotations;
  rsrc_source_parameters : aliased_source_parameter list;
}

module From = struct
  type join = {
    src : resolved_source;
    kind : Schema.Join.typ;
    cond : join_condition;
    pos : Pos.t;
  }

  type t = {
    base : resolved_source;
    joins : join list;
  }

  let sources { base; joins } = base :: List.map (fun j -> j.src) joins

  let dynamic_columns from =
    List.concat_map (fun src -> src.rsrc_dynamic) (Option.map_default sources [] from)

  let annotations from =
    List.fold_left
      (fun annotations src -> merge_stmt_annotations annotations src.rsrc_annotations)
      no_stmt_annotations (sources from)
end

module Table_refs : sig
  type t
  val of_expr : env:env -> Sql.expr -> t
  val of_exprs : env:env -> Sql.expr list -> t
  val may_refer : Sql.join_source -> t -> bool
end = struct
  type t = String_set.t option

  let anything = None

  let empty = Some String_set.empty

  let union a b =
    match a, b with
    | Some x, Some y -> Some (String_set.union x y)
    | None, _ | _, None -> anything

  let of_attr attr =
    String_set.of_list (List.map (fun (s : table_name) -> s.tn) attr.Schema.Source.Attr.sources)

  let rec of_expr ~env = function
    | Sql.Column c -> Option.map of_attr (resolve_column_opt ~env c.collated)
    | SelectExpr _ -> anything
    | e -> of_exprs ~env (sub_exprs e)

  and of_exprs ~env l = List.fold_left (fun acc e -> union acc (of_expr ~env e)) empty l

  let may_refer source =
    Option.map_default (String_set.mem (Sql.join_source_name source).tn) true
end

(* Whether the equalities of [expr] bind a whole key out of [keys]. [column] tells a column of the
   keyed row, by its name, from a column fixed before that row, each with its declared type. *)
let binds_unique_key ~keys ~column expr =
  let operand = function
    | Sql.Param ({ typ; _ }, _) -> `Value (`Param (Source_type.kind_to_type_kind typ.t))
    | Value { collated; collation = None } -> `Value (`Literal collated.t)
    | Column { collated; collation = None } ->
      (match column collated with
       | `Keyed _ as keyed -> keyed
       | `Fixed declared -> `Value (`Column declared)
       | `Unknown -> `Unknown)
    | Column _ | Value _ | Inparam _ | Choices _ | InChoice _ | Fun _ | SelectExpr _
    | InTupleList _ | OptionActions _ | Case _ | Of_values _ -> `Unknown
  in
  let bound_part a b =
    match operand a, operand b with
    | `Keyed (name, key), `Value value | `Value value, `Keyed (name, key) ->
      (match Dialect.Semantic.key_match key value with `One_key -> Some name | `Many_keys -> None)
    | (`Keyed _ | `Value _ | `Unknown), (`Keyed _ | `Value _ | `Unknown) -> None
  in
  let open Constraint.StringSet in
  let rec bound_parts = function
    | Sql.Fun { kind = Logical And; parameters; _ } ->
      List.fold_left (fun acc e -> union acc (bound_parts e)) empty parameters
    | Fun { kind = Comparison Comp_equal; parameters = [a; b]; _ } ->
      b |> bound_part a |> Option.map_default singleton empty
    | Choices (_, branches) ->
      let of_branch c = Stdlib.Option.fold ~none:empty ~some:bound_parts c.body in
      (match branches with
       | [] -> empty
       | hd :: tl -> List.fold_left (fun acc b -> inter acc (of_branch b)) (of_branch hd) tl)
    | Fun _ | Value _ | Param _ | Inparam _ | Column _ | Of_values _ | SelectExpr _
    | InChoice _ | OptionActions _ | InTupleList _ | Case _ -> empty
  in
  let bound = bound_parts expr in
  List.exists (fun k -> subset k bound) keys

(* [from] is the FROM clause that [table] is a source of *)
let matches_at_most_one_row ~env ~from table expr =
  let table_name = Sql.join_source_name table in
  let belongs (a : table_name Schema.Source.Attr.t) =
    List.exists (fun (s : table_name) -> s.tn = table_name.tn) a.sources
  in
  let table_attrs =
    List.filter_map
      (fun a -> if belongs a then Some a.Schema.Source.Attr.attr else None)
      env.schema
  in
  let declared (column : table_name Schema.Source.Attr.t) =
    let stored src =
      Stdlib.Option.bind src.rsrc_physical_table (fun (table : join_source) ->
        if List.equal equal_table_name column.sources (table.table :: Stdlib.Option.to_list table.alias)
        then Tables.find_stored table.table else None)
    in
    match List.filter_map stored (Option.map_default From.sources [] from) with
    | [ table ] -> Tables.declared_type table ~column_name:column.attr.name
    | [] -> Declared_type.of_query_column column.attr
    | _ :: _ :: _ -> Declared_type.Opaque
  in
  binds_unique_key ~keys:(unique_keys table_attrs) expr ~column:(fun col ->
    match resolve_column_opt ~env col with
    | Some attr when belongs attr -> `Keyed (attr.attr.name, declared attr)
    | Some attr -> `Fixed (declared attr)
    | None -> `Unknown)

module Table_elimination = struct

  module Id_set = Set.Make(Int)
  module Id_map = Map.Make(Int)

  type candidate = {
    table : Sql.join_source;
    join : From.join;
  }

  let join_id c = fst c.join.pos

  let eliminate ~env ~from ~columns ~where ~group ~having ~order final_schema from_params =
    let unchanged = final_schema, from_params in
    let joins = Option.map_default (fun f -> f.From.joins) [] from in
    let eliminable ({ From.src; kind; cond; pos = _ } as join) =
      let has_params = expr_exists (function
        | Sql.Param _ | Inparam _ | InTupleList _ | Choices _ | InChoice _
        | OptionActions _ | SelectExpr _ -> true
        | Value _ | Column _ | Of_values _ | Fun _ | Case _ -> false)
      in
      match kind, cond, src.rsrc_physical_table with
      | Schema.Join.Left, Schema.Join.On e, Some table
        when not (has_params e) && matches_at_most_one_row ~env ~from table e ->
        Some { table; join }
      | _ -> None
    in
    let is_implicit j = match j.From.cond with
      | Schema.Join.Natural | Using _ -> true
      | On _ | Default -> false
    in
    let rec after_last_implicit l =
      match List.dropwhile (not $ is_implicit) l with
      | [] -> l
      | _ :: rest -> after_last_implicit rest
    in
    let candidates =
      joins
      |> after_last_implicit
      |> List.filter_map eliminable
      |> List.fold_left (fun m c -> Id_map.add (join_id c) c m) Id_map.empty
    in
    if Id_map.is_empty candidates then unchanged else
    let outside_select_list = option_list where @ group @ option_list having @ List.map fst order in
    let query_exprs =
      List.filter_map (fun c -> match c.Sql.value with
        | All | AllOf _ -> None
        | Expr ({ value = e; _ }, _) -> Some e)
        columns
      @ outside_select_list
    in
    if List.exists is_windowing query_exprs then unchanged else
    let keys_where p m = Id_map.fold (fun k v acc -> if p k v then Id_set.add k acc else acc) m Id_set.empty in
    let used_elsewhere =
      let static_select_list =
        List.concat_map (fun c -> match c.Sql.value with
          | All | AllOf _ -> []
          | Expr ({ value = Choices (_, choices); _ }, _) ->
            List.filter_map (function
              | { body = Some (Sql.Column _) | None; _ } -> None
              | { body = Some e; _ } -> Some e) choices
          | Expr ({ value = Column _; _ }, _) -> []
          | Expr ({ value = e; _ }, _) -> [e])
          columns
      in
      Table_refs.of_exprs ~env (outside_select_list @ static_select_list)
    in
    let condition_refs =
      List.fold_left (fun m { From.cond; pos; _ } ->
        match cond with
        | Schema.Join.On e ->
          let refs = Table_refs.of_expr ~env e in
          let j = fst pos in
          let referenced =
            candidates
            |> keys_where (fun _ c -> Table_refs.may_refer c.table refs)
            |> Id_set.remove j
          in
          Id_map.add j referenced m
        | Default | Natural | Using _ -> m)
        Id_map.empty joins
    in
    let condition_refs_of j = condition_refs |> Id_map.find_opt j |> Option.default Id_set.empty in
    let saturate refs set =
      let rec go s =
        let expanded = Id_set.fold (fun j -> Id_set.union (refs j)) s s in
        if Id_set.equal expanded s then s else go expanded
      in
      go set
    in
    let redundant_ids =
      let unreferenced =
        keys_where (fun _ c -> not (Table_refs.may_refer c.table used_elsewhere)) candidates
      in
      let retained = Id_set.diff (keys_where (fun _ _ -> true) condition_refs) unreferenced in
      Id_set.diff unreferenced (saturate condition_refs_of retained)
    in
    let direct i = Id_set.inter (condition_refs_of i) redundant_ids in
    let by_table =
      Id_set.fold (fun j m ->
        let tn = (Sql.join_source_name (Id_map.find j candidates).table).tn in
        String_map.update tn (fun old -> Some (Id_set.add j (Option.default Id_set.empty old))) m)
        redundant_ids String_map.empty
      |> String_map.map (saturate direct)
    in
    let join_of_column a =
      List.find_map (fun s -> String_map.find_opt s.tn by_table) a.Schema.Source.Attr.sources
    in
    let annotate_column needed field =
      match join_of_column field.Sql.field_attr with
      | None -> needed, field
      | Some pre ->
        Id_set.union needed pre,
        { field with Sql.join_deps = Id_set.elements pre }
    in
    let pid =
      List.find_map (function
        | DynamicWithSources (p, _) -> Some p
        | AttrWithSources _ -> None) final_schema
    in
    let needed, final_schema =
      List.fold_left_map (fun needed -> function
        | DynamicWithSources (p, cols) ->
          let needed, cols = List.fold_left_map annotate_column needed cols in
          needed, DynamicWithSources (p, cols)
        | AttrWithSources _ as x -> needed, x)
        Id_set.empty final_schema
    in
    let holes = match pid with
    | None -> []
    | Some pid ->
      needed
      |> Id_set.elements
      |> List.map (fun j ->
        let c = Id_map.find j candidates in
        Sql.DynamicSelectJoin { pid; pos = c.join.pos; source = c.table })
    in
    let by_position a b = Int.compare (Sql.var_pos a) (Sql.var_pos b) in
    final_schema, List.merge by_position from_params (List.sort ~cmp:by_position holes)
end

let propagate_meta ~meta_of =
  let push_to ctx (_, f) = f ctx in
  let opaque = Some (Meta.empty ()) in
  let class_meta = function [] -> opaque | l -> Meta.common_all (List.map fst l) in
  let seal l = Meta.of_option (class_meta l) in
  let node same_domain put =
    let own = class_meta same_domain in
    own, (fun ctx -> put (Meta.common (Meta.declared ctx) own |> Meta.of_option))
  in
  let rec aux e =
    match e with
    | Sql.Param (p, m) -> None, (fun ctx -> Sql.Param (p, Meta.merge_right ctx m))
    | Inparam (p, m) -> None, (fun ctx -> Sql.Inparam (p, Meta.merge_right ctx m))
    | Value _ -> None, const e
    | Column col -> meta_of (`Column col.collated), const e
    | SelectExpr (select, _) -> meta_of (`Select select), const e
    | Of_values _ -> opaque, const e
    | InTupleList _ -> opaque, (fun _ -> map_sub_exprs without_meta e)
    | InChoice (n, k, x) -> unary x (fun x -> Sql.InChoice (n, k, x))
    | OptionActions ({ choice; _ } as o) -> unary choice (fun choice -> Sql.OptionActions { o with choice })
    | Choices (n, l) ->
      let l = List.map (fun c -> { c with body = Option.map aux c.body }) l in
      let same_domain = List.filter_map (fun c -> c.body) l in
      node same_domain (fun ctx ->
        Sql.Choices (n, List.map (fun c -> { c with body = Option.map (push_to ctx) c.body }) l))
    | Case ({ value = { case; branches; else_ }; _ } as located) ->
      let case = Option.map without_meta case in
      let branches = List.map (fun (b : Sql.case_branch) -> without_meta b.when_, aux b.then_) branches in
      let else_ = Option.map aux else_ in
      let same_domain = List.map snd branches @ option_list else_ in
      node same_domain (fun ctx ->
        let value = {
          case;
          branches = List.map (fun (when_, a) -> { Sql.when_; then_ = push_to ctx a }) branches;
          else_ = Option.map (push_to ctx) else_
        } in
        Sql.Case { located with value })
    | Fun ({ kind; parameters; _ } as fn) ->
      let kind = Sql.map_kind_exprs without_meta kind in
      match Sql.signature kind (List.length parameters) with
      | None -> opaque, const (Fun { fn with kind; parameters = List.map without_meta parameters })
      | Some (ret, sig_args) ->
        let is_var v = function Type.Var w -> Int.equal v w | Type.Typ _ -> false in
        let paired = List.combine sig_args (List.map aux parameters) in
        let sharing v = List.filter_map (fun (a, x) -> if is_var v a then Some x else None) paired in
        let same_domain = match ret with Type.Var v -> sharing v | Type.Typ _ -> [] in
        let push_arg ctx (a, x) =
          push_to (match a with
            | Type.Var v when is_var v ret -> ctx
            | Type.Var v -> seal (sharing v)
            | Type.Typ _ -> Meta.empty ()) x
        in
        node same_domain (fun ctx -> Fun { fn with kind; parameters = List.map (push_arg ctx) paired })
  and unary x rebuild =
    let a = aux x in
    node [ a ] (fun ctx -> rebuild (push_to ctx a))
  and without_meta e = push_to (Meta.empty ()) (aux e)
  in
  aux

let push_meta ~meta_of ctx e = snd (propagate_meta ~meta_of e) ctx

(** resolve each name reference (Column, Inserted, etc) into ResValue or ResFun of corresponding type *)
let rec resolve_columns env expr =
  if !Config.debug then
  begin
    eprintf "\nRESOLVE COLUMNS %s\n%!" (expr_to_string expr);
    eprintf "schema: "; Schema.print (Schema.Source.to_schema env.schema);
    Tables.print stderr (List.map source_table_columns env.tables);
  end;
  let expr = push_meta ~meta_of:(meta_of ~env) (Meta.empty ()) expr in
  let rec each e =
    match e with
    | Value x -> ResValue x.collated
    | Column col ->
      let resolved = resolve_column ~env col.collated in
      let attr = (Attr_refinement.refine_nullability env.attr_refinement resolved).attr in
      begin match col.collated.tname, resolved.sources with
      | None, _ :: _ ->
        List.iter (fun source -> Source_parameter.ask env.relation_binding (Lacks (row_field source col.collated.cname)))
          env.local_source_parameters
      | Some _, _ | None, [] -> ()
      end;
      ResValue (value_domain attr)
    | OptionActions { choice; pos; kind } ->
      let choice_id = match bool_choice_id choice with
      | Some choice_id -> choice_id
      | None ->
        fail "BoolChoices expected a parameter, but isn't presented. Use regular Choices for this kind of logic"
      in
      ResOptionActions { res_choice = each choice; choice_id; pos; kind }
    | Param (x, m) -> ResParam (make_param ~id:x.id ~typ:(Source_type.to_infer_type x.typ), m)
    | InTupleList ({ value = { exprs; param_id; kind_in_tuple_list; }; pos } ) ->
      let res_exprs = List.map (fun expr ->
        let res_expr = each expr in
        match res_expr with
        | ResValue _
        | ResParam _ -> res_expr
        | ResCase _
        | ResSelect _
        | ResFun _ ->
          reject_source_parameters "a source parameter in the left part of IN @tuples is not supported"
            (fst (get_params_of_res_expr env res_expr));
          res_expr
        | ResInparam _
        | ResChoices _
        | ResInTupleList _
        | ResOptionActions _
        | ResInChoice _ -> fail "unsupported expression %s kind for WHERE e IN @tuplelist" (show_res_expr res_expr)
      ) exprs in
      let res_exprs = List.map2 (fun e re ->
        match e with
        | Column col -> re, (resolve_column ~env col.collated).attr.meta
        | _ -> re, Meta.empty ()
      ) exprs res_exprs in
      ResInTupleList {param_id; res_in_tuple_list = Res res_exprs; kind = kind_in_tuple_list; pos }
    | Inparam (x, m) -> ResInparam (make_param ~id:x.id ~typ:(Source_type.to_infer_type x.typ), m)
    | InChoice (n, k, x) -> ResInChoice (n, k, each x)
    | Choices (n, l) -> ResChoices (n, List.map (fun c -> { c with body = Option.map each c.body }) l)
    | Fun { kind; parameters; over; fn_pos; _ } ->
      ResFun { kind = source_fun_kind_to_infer kind; parameters = List.map each parameters; over; fn_pos; ret = None }
    | Case { value = { case; branches; else_ }; pos } ->
      let case = Option.map each case in
      let branches = List.map (fun { Sql.when_; then_ } -> { when_ = each when_; then_ = each then_ }) branches in
      let else_ = Option.map each else_ in
      ResCase { value = { case; branches; else_; result_type = None }; pos }
    | Of_values col -> begin match Hashtbl.find_opt env.insert_resolved_types col with
      | Some t -> ResValue t
      | None -> fail "VALUES(col) as an expression is only acceptable in ON DUPLICATE KEY UPDATE context"
      end
    (* nested select *)
    | SelectExpr (select, usage) ->
      let (schema, p, _, annotations) = eval_select_full { env with scope = Subquery } select in
      let schema = attrs_only "nested select cannot have dynamic attributes" schema in
      let schema' = Schema.Source.to_schema schema in
      (* represet nested selects as functions with sql parameters as function arguments, some hack *)
      match schema, usage with
      | [ { attr = {domain; _}; _ } ], `AsValue ->
        (* This function should be raised? *)
        let rec with_count = function
            | Case { value = { case = _; branches; else_ }; _ } ->
              let then_exprs = List.map (fun b -> b.Sql.then_) branches in
              let all_results_exprs = then_exprs @ (option_list else_) in
              List.find_map with_count all_results_exprs
            | Fun { kind = Agg Count; over = None; _ }
            | SelectExpr (_, _) -> Some domain
            | Fun { parameters; over = None; _ } -> List.find_map with_count parameters
            | Choices (_, chs) ->
              List.fold_left (fun acc c -> match acc with
                | None -> None
                | Some _ -> Stdlib.Option.bind c.body with_count
              ) (Some domain) chs
            | OptionActions { choice; _ } -> with_count choice
            | Fun { over = Some _; _ }
            | Value _| Param _| Inparam _ | InChoice _
            | Column _| InTupleList _ | Of_values _ -> None
        in
        let default_null = Type.make_nullable domain in
        (* The only way to have a result in a subquery is to use the COUNT function wihout the HAVING expression.
           Any other expression could possibly return no rows. *)
        let typ = match select.select_complete.select with
        | ({ having = Some _; _ }, _) -> Type.nullable domain.t
        | ({ columns = [{ value = Expr ({ value = c; _ }, _); _ }]; _ }, _) -> c |> with_count |> Option.default default_null
        | ({ columns = [_]; _ }, _) -> default_null
        | _ -> raise (Schema.Error (schema', "nested sub-select used as an expression returns more than one column"))
        in
        ResSelect (typ, p, annotations)
      | _, `AsValue -> raise (Schema.Error (schema', "only one column allowed for SELECT operator in this expression"))
      | _, `Exists -> ResSelect (Type.depends Any, p, annotations)
  in
  each expr

(** assign types to parameters where possible *)
and assign_types env expr =
  let { set_tyvar_strict; _ } = env in
  let option_split = function None -> None, None | Some (x,y) -> Some x, Some y in
  let unified = Source_parameter.unified env.relation_binding in
  let common order join types = join (List.map (unified order types) types) in
  let assign_params inferred x =
    match x with
    | ResParam ({ id; typ; }, m) when Type.is_any typ -> ResParam (make_param ~id ~typ:inferred, m)
    | ResInparam ({ id; typ; }, m) when Type.is_any typ -> ResInparam (make_param ~id ~typ:inferred, m)
    | x -> x
  in
  let rec typeof_ (e:res_expr) = (* FIXME simplify *)
    match e with
    | ResValue t -> e, `Ok t
    | ResParam (p, _) -> e, `Ok p.typ
    | ResInparam (p, _) -> e, `Ok p.typ
    | ResSelect (t, _, _) -> e, `Ok t
    | ResOptionActions choice ->
      let (res_choice, t) = typeof choice.res_choice in
      let t =
        match common Lower_bound Type.common_subtype [Type.depends Bool; get_or_failwith t] with
        | None -> `Error "no common subtype for ResOptionActions"
        | Some t -> `Ok t
      in
      ResOptionActions { choice with res_choice }, t
    | ResInTupleList { param_id; res_in_tuple_list; kind; pos } ->
      (match res_in_tuple_list with
      | Res res_exprs -> ResInTupleList { param_id;
        res_in_tuple_list = ResTyped (List.map (fun (expr, meta) ->
          let typ = expr |> typeof |> snd |> get_or_failwith in
          if Type.is_any typ then
              fail "If you need to have a field as parameter in the left part you should specify a type"
          else typ, meta
        ) res_exprs); kind; pos }, `Ok (Type.strict Bool)
      | ResTyped _ -> assert false
      )
    | ResInChoice (n, k, e) -> let e, t = typeof e in ResInChoice (n, k, e), t
    | ResChoices (n,l) ->
      let (e,t) = List.split @@ List.map (fun c -> option_split @@ Option.map typeof c.body) l in
      let t =
        match common Lower_bound Type.common_subtype @@ List.map get_or_failwith @@ List.filter_map identity t with
        | None -> `Error "no common subtype for all choice branches"
        | Some t -> `Ok t
      in
      (* We can order by different columns with the different types *)
      let assign_any e = if env.is_order_by then e else assign_params (get_or_failwith t) e in
      ResChoices (n, List.map2 (fun c e -> { c with body = Option.map assign_any e }) l e), t
    | ResCase {
        value = { case; branches; else_; result_type = _ };
        pos
      } ->
      let (case_e, case_t) = option_split @@ Option.map typeof case in
      let (else_, else_t) = option_split @@ Option.map typeof else_ in
      let (whens_e, whens_t) = List.split @@ List.map (fun { when_; _ } -> typeof when_) branches in
      let (thens_e, thens_t) = List.split @@ List.map (fun { then_; _} -> typeof then_) branches in
      let whens_t =
        let types = List.map get_or_failwith @@ whens_t in
        match common Comparable Type.common_supertype @@ Option.map_default get_or_failwith (Type.depends Bool) case_t :: types with
        | None -> fail "no common supertype for all case when branches"
        | Some t -> t
      in
      let thens_t =
        let types = List.map get_or_failwith @@ thens_t in
        let is_exhausted = match whens_t.t with
          | Union { ctors; _ } ->
            (* Since we have string literals, we can check if the enums are already exhausted or if a default case is required *)
            let values = Type.Enum_kind.Ctors.of_list @@ List.filter_map (function ResValue { t = StringLiteral v; _ } -> Some v | _ -> None) whens_e in
            Type.Enum_kind.Ctors.compare values ctors = 0
          | Int | UInt64 | Text | Blob | Float | Datetime | FloatingLiteral _
          | Decimal _ | Any | One_or_all | Json | StringLiteral _ | Json_path | Bool | Row_field _ -> false in
        let exhaust_checked = if is_exhausted then types else List.map Type.make_nullable types in
        match common Upper_bound Type.common_supertype @@ Option.map_default (fun else_t -> types @ [get_or_failwith else_t]) exhaust_checked else_t with
        | None -> fail "no common supertype for all case then branches"
        | Some t -> t
      in
      let thens_e = List.map (assign_params thens_t) thens_e in
      let whens_e = List.map (assign_params whens_t) whens_e in
      let else_ = Option.map (assign_params thens_t) else_ in
      let case = Option.map (assign_params whens_t) case_e in
      let branches = List.map2 (fun when_ then_ -> { when_; then_ }) whens_e thens_e in
      ResCase {
        value = { case; branches; else_; result_type = Some thens_t };
        pos
      }, `Ok thens_t
    | ResFun { kind; parameters; over; fn_pos; ret = _ }  ->
        let open Type in
        let (params,types) = parameters |> List.map typeof |> List.split in
        let types = List.map get_or_failwith types in
        let show_func () =
          sprintf "%s applied to (%s)"
            (string_of_func kind)
            (String.concat ", " @@ List.map show types)
        in
        if !Config.debug then eprintfn "func %s" (show_func ());
        let convert_args ret args =
          let typevar = Hashtbl.create 10 in
          let arguments = List.combine args types in
          let as_column = Hashtbl.create 10 in
          List.iter (fun (arg, _) ->
            match arg with
            | Var i when not (Hashtbl.mem as_column i) ->
              let order : Source_parameter.order = if equal_tyvar ret arg then Lower_bound else Comparable in
              let group = List.filter_map (fun (other, typ) -> if equal_tyvar other arg then Some typ else None) arguments in
              Hashtbl.add as_column i (unified order group)
            | Var _ | Typ _ -> ())
            arguments;

          let resolved_args = List.map (fun (arg, typ) ->
            match arg with
            | Typ arg_ty ->
                let same = unified Comparable [arg_ty; typ] in
                begin match common_type (same arg_ty) (same typ) with
                | Some typ -> Typ typ
                | None -> fail "types %s and %s do not match in %s" (show arg_ty) (show typ) (show_func ())
                end
            | Var i ->
                let same = Hashtbl.find as_column i in
                let var = Hashtbl.find_default typevar i typ in
                begin match common_type (same var) (same typ) with
                | Some t ->
                    if !Config.debug then Type.(eprintfn "common_type %s %s = %s" (show var) (show typ) (show t));
                    Hashtbl.replace typevar i t;
                    arg
                | None ->
                    fail "types %s and %s for %s do not match in %s"
                      (show var) (show typ) (string_of_tyvar arg) (show_func ())
                end
          ) arguments in

          if !Config.debug then
            Hashtbl.iter (fun i typ -> eprintfn "%s : %s" (string_of_tyvar (Var i)) (show typ)) typevar;

          let resolve_arg = function
            | Typ t -> t
            | Var i -> Hashtbl.find typevar i
          in
          List.map resolve_arg resolved_args, resolve_arg ret in

        (* With GROUP BY, the query returns no rows if no groups exist. With OVER clause, the query returns no rows if the outer query filter eliminates all rows.
           In both cases, if we're in a context that expects a value (like a subquery), the result should be nullable. *)
        let aggregates_a_row =
          env.query_has_grouping || Option.map_default (fun o -> o.frame_has_a_row) false over in
        let consider_agg_nullability typ =
          match typ.nullability with
          | (Strict | Nullable_as _) when aggregates_a_row -> typ
          | Strict | Nullable_as _ | Nullable | Depends -> make_nullable typ
        in

        let first_strict ret args =
          let has_one_strict = List.exists (fun arg -> equal_nullability arg.nullability Strict) types in
          let ret = if has_one_strict then make_strict ret
            else match List.concat_map nullable_as_fields types with
            | [] -> args |> common_nullability |> undepend ret
            | fields -> { ret with nullability = nullable_as fields } in
          ret , args
        in

        let convert (ret, args) = convert_args ret args in
        let rec infer_fn func types = match func, types with
        | Multi { ret; fixed_args; repeating_pattern }, t ->
          let fixed_count = List.length fixed_args in
          let pattern_length = List.length repeating_pattern in
          let total_args = List.length types in
          begin match Sql.multi_args ~fixed_args ~repeating_pattern total_args with
          | Some args -> infer_fn (F (ret, args)) t
          | None when total_args < fixed_count ->
            fail "function %s requires at least %d arguments, got %d"
              (show_func ()) fixed_count total_args
          | None when Int.equal pattern_length 0 ->
            fail "function %s requires exactly %d arguments, got %d"
              (show_func ()) fixed_count total_args
          | None ->
            fail "function %s requires %d fixed args + multiples of %d args, got %d"
              (show_func ()) fixed_count pattern_length total_args
          end
        | Agg Count, ([] (* asterisk *) | [_]) -> strict Int, types
        | Agg Avg, [_] -> consider_agg_nullability @@ nullable Float, types
        | Agg Self, [_] -> let args, ret = convert Sql.agg_same_type in consider_agg_nullability ret, args
        | Agg (With_order { with_order_kind = Group_concat; _ }), ((_ :: _) as params) ->
          let ret = depends Text in
          let nullability = common_nullability (ret :: params) in
          consider_agg_nullability @@ (undepend ret nullability), types
        | Agg (With_order { with_order_kind = Json_arrayagg; _ }), [t1] ->
          let ret = depends Json in
          let nullability = common_nullability [ret; t1] in
          consider_agg_nullability @@ (undepend ret nullability), types
        | Agg _, _ -> fail "cannot use this grouping function with %d parameters" (List.length types)
        | F (_, args), _ when List.length args <> List.length types -> fail "wrong number of arguments : %s" (show_func ())
        | Null_handling nulls, _ ->
          let args, ret = convert (Sql.null_handling_signature nulls (List.length types)) in
          begin match nulls with
          | Null_if -> make_nullable ret, args
          | Coalesce _ | If_null -> first_strict ret args
          end
        | F (ret, args), _ ->
          let args, ret = convert (ret, args) in
          undepend ret (common_nullability args), args
        | Arith t, _ -> infer_fn (Ret t) types
        | (Membership | Range | Like | Like_escape) as func, _ ->
          begin match Sql.signature func (List.length types) with
          | Some (ret, args) -> infer_fn (F (ret, args)) types
          | None -> fail "wrong number of arguments : %s" (show_func ())
          end
        | Ret t, _ when Type.is_any t -> (* lame *)
          begin match common Upper_bound common_supertype types with
          | Some t -> t, List.map (const t) types
          | None -> { t = Any; nullability = common_nullability types }, types
          end
        | Ret ret, _ ->
          let nullability = common_nullability @@ ret :: types in (* remove this when subqueries are taken out separately *)
          { ret with nullability }, types (* ignoring arguments FIXME *)
        | Quantified_comparison { op; _ }, _ -> infer_fn (Comparison op) types
        | Comparison op, _ ->
          let args, ret = convert (Sql.comparison_signature op) in
          begin match op with
          | Not_distinct_op | Is_null | Is_not_null -> ret, args
          (* In this expression, where set_tyvar_strict is set (currently only for WHERE) we treat the parameters as non-null by default. *)
          | Comp_equal | Comp_num_cmp | Comp_text_cmp | Comp_num_eq when set_tyvar_strict ->
            ret, List.map2 (fun param_expr inferred_type ->
              match param_expr with
              | ResParam _ -> make_strict inferred_type
              | _ -> inferred_type
            ) parameters args
          | Comp_equal | Comp_num_cmp | Comp_text_cmp | Comp_num_eq ->
            undepend ret (common_nullability args), args
          end
        | Negation, [_] ->
          infer_fn (fixed Bool [Bool]) types
        | Negation, _ -> fail "negation requires a single argument"
        | Logical _, [_ ; _] ->
          infer_fn (fixed Bool [Bool; Bool]) types
        | Logical _, _ -> fail "logical operators require two arguments"
        | Col_assign { ret_t; col_t; arg_t }, [a; b] ->
          let args, ret = convert (ret_t, [col_t; arg_t]) in
          let t =
            if !Config.allow_write_notnull_null && Dialect.Semantic.is_non_strict_mode_is_exists() then
            undepend ret (common_nullability args)
            else
            let nullability = match order_nullability a.nullability b.nullability with
              | `Equal n -> n
              | `Nullable_Strict -> b.nullability
              | `Strict_Nullable -> fail "Cannot assign nullable value to a non-nullable column %s" (show_func ())
            in
            { ret with nullability }
          in
          t, args
        | Col_assign _, _ -> fail "SET operation requires two arguments"
        in
        let (ret,inferred_params) = infer_fn kind types in
        ResFun { kind; parameters = (List.map2 assign_params inferred_params params); over; fn_pos; ret = Some ret }, `Ok ret
  and typeof expr =
    let r = typeof_ expr in
    if !Config.debug then eprintfn "%s is typeof %s" (Type.show @@ get_or_failwith @@ snd r) (show_res_expr @@ fst r);
    r
  in
  typeof expr

and resolve_types env expr =
  let expr = expr |> resolve_columns env in
  try
    assign_types env expr
  with
    exn ->
      if !Config.debug then begin
        eprintfn "resolve_types failed with %s at:" (Printexc.to_string exn);
        eprintfn "%s" (show_res_expr expr)
      end;
      raise exn

and meta_of ~env = function
  | `Column col ->
    Stdlib.Option.bind (resolve_column_opt ~env col)
      (fun a -> Meta.declared (Attr_refinement.apply env.attr_refinement a).attr.meta)
  | `Select { select_complete = { select = ({columns = [{ value = Expr ({ value; _ }, _); _ }]; from; _}, _); _ }; cte } ->
    let ctes = match cte with Some cte -> let (ctes, _, _) = eval_cte ~relation_binding:env.relation_binding cte in ctes | None -> [] in
    let env, _, _, _ = eval_nested { env with ctes = ctes @ env.ctes; scope = Subquery } from in
    Some (carried_meta ~env value)
  | `Select _ -> Some (Meta.empty ())

and carried_meta ~env e = Meta.of_option (fst (propagate_meta ~meta_of:(meta_of ~env) e))

and resolve_column_assignments ~env l =
  let open Schema.Source in
  let open Attr in
  let all = all_columns (List.map (fun source ->
    let name, columns = source_table_columns source in
    Schema.Source.of_schema ~sources:[name] columns) env.tables) in
  let env = { env with schema = all } in
  l |> List.map begin fun (col,expr) ->
    let resolved = resolve_column ~env col in
    (* non nullifiable: once a column value is set to non-NULL, it can never be updated back to NULL *)
    let resolved =
      if env.is_update && Meta.get_is_non_nullifiable resolved.attr.meta then
        Attr.map_attr (fun a ->
          { a with domain = Type.make_strict a.domain; extra = Constraints.add NotNull a.extra }) resolved
      else resolved in
    (* autoincrement is special - nullable on insert, strict otherwise *)
    let typ = Sql.make_collated ~collated:(
      if Constraints.mem Autoincrement resolved.attr.extra
      then Type.nullable resolved.attr.domain.t else resolved.attr.domain) () in
    if !Config.debug then eprintfn "column assignment %s type %s" col.cname (Type.show typ.collated);
    (* add equality on param and column type *)
    let with_default e =
      if not @@ Constraints.mem WithDefault resolved.attr.extra
      then fail "Column %s doesn't have default value" col.cname
      else e
    in
    let assign e =
      let e = push_meta ~meta_of:(meta_of ~env) resolved.attr.meta e in
      Fun { fn_name = "col_assign"; kind = Col_assign { ret_t = Var 0; col_t = Var 0; arg_t = Var 0 };
            parameters = [Value typ; e]; over = None; fn_pos = Sql.dummy_pos; callee = Builtin_syntax }
    in
    match expr with
    (* FIXME hack, should propagate properly *)
    | RegularExpr ((Choices _ | OptionActions _) as e) -> map_sub_exprs assign e
    | RegularExpr e -> assign e
    | WithDefaultParam (e, pos) -> with_default @@ OptionActions { choice = assign e; pos; kind = SetDefault }
    | AssignDefault -> with_default @@ (Value typ)
  end

and infer_schema env columns =
(*   let all = tables |> List.map snd |> List.flatten in *)
  let refine = Attr_refinement.apply env.attr_refinement in
  let resolve1 = function
    | { value = All; pos } ->
      List.map (fun x -> AttrWithSources { value = refine x; pos }) env.schema, []
    | { value = AllOf t; pos } ->
      List.map (fun x -> AttrWithSources { value = refine x; pos }) (schema_of ~env t), []
    | { value = Expr ({ value = expr; pos = expr_pos }, alias); _ } ->
      let apply_alias col =
        Option.map_default
          (fun alias ->
            Schema.Source.Attr.map_attr
              (fun attr -> { attr with name = alias.value }) col)
          col alias
      in
      let resolve_expr = function
        | Column c -> resolve_column ~env c.collated
        | e ->
          let _, t = resolve_types env e in
          let domain = get_or_failwith t in
          { Schema.Source.Attr.attr = unnamed_attribute ~meta:(carried_meta ~env e) domain;
            sources = [] }
      in
      let col =
        match expr with
        | Choices (p, choices) when dynamic_allowed env ->
          let dynamic =
            List.filter_map (fun { ctor = field_id; body; _ } ->
              Option.map (fun choice_e ->
              let field_attr =
                choice_e
                |> resolve_expr |> refine
                |> Schema.Source.Attr.map_attr (fun attr -> unnamed_attribute ~meta:attr.meta attr.domain)
                |> apply_alias
              in
              { Sql.field_id; field_attr; join_deps = [] })
                body)
              choices
          in
          DynamicWithSources (p, dynamic)
        | e ->
          AttrWithSources { value = e |> resolve_expr |> refine |> apply_alias; pos = expr_pos }
      in
      let result_aliases =
        match alias, col with
        | Some alias, AttrWithSources { value = { attr; _ }; _ } ->
          [ { value = attr; pos = alias.pos } ]
        | Some _, DynamicWithSources _ | None, _ -> []
      in
      [ col ], result_aliases
  in
  let schemas, result_aliases = List.split (List.map resolve1 columns) in
  List.concat schemas, List.concat result_aliases

and get_params env e =
  let (e, _) = resolve_types env e in
  get_params_of_res_expr env e

(*
let _ =
  let e = Sub [Value Type.Text; Param (Next,None); Sub []; Param (Named "ds", Some Type.Int);] in
  e |> get_params |> to_string |> print_endline
*)

and get_params_of_columns env columns =
  let get = function
  | { value = (All | AllOf _); _ } -> [], no_stmt_annotations
  | { value = Expr ({ value = Choices (p, choices); _ }, _); _ } when dynamic_allowed env ->
    let (ctors, annotations) =
      List.fold_right (fun ({ ctor = n; body; _ } as c) (ctors, annotations) ->
        match body with
        | Some (Column { collated = { cname; tname; cpos }; _ })
            when Pos.equal cpos dummy_pos ->
          let sql = tname |> Option.map_default (fun t -> Printf.sprintf "%s.%s" (show_table_name t) cname) cname in
          Verbatim (Stdlib.Option.value ~default:cname n.value, sql) :: ctors, annotations
        | None ->
          Simple { c with body = None } :: ctors, annotations
        | Some e ->
          let (vars, body_annotations) = get_params env e in
          Simple { c with body = Some vars } :: ctors,
          merge_stmt_annotations body_annotations annotations)
        choices ([], no_stmt_annotations)
    in
    [DynamicSelect (p, ctors)], annotations
  | { value = Expr ({ value; _ }, _); _ } -> get_params env value
  in
  merge_params (List.map get columns)

and get_params_opt env = function
  | Some x -> get_params env x
  | None -> [], no_stmt_annotations

and get_params_l env l = merge_params (List.map (get_params env) l)

and do_join (env, params, annotations) { From.src; kind; cond; _ } =
  let joined = Qualified_attr.Set.of_list (List.map Qualified_attr.of_attr src.rsrc_schema) in
  let is_joined key = Qualified_attr.Set.mem key joined in
  let is_accumulated key = not (is_joined key) in
  let both = const true in
  let neither = const false in
  let filtered, survives_padding =
    match kind with
    | Inner | Straight -> both, both
    | Left -> is_joined, is_accumulated
    | Right -> is_accumulated, is_joined
    | Full -> neither, neither
  in
  let constrains col = filtered (Qualified_attr.of_attr col) in
  let survives_padding = Attr_refinement.restrict_not_null survives_padding in
  let common_columns = match cond with
    | Natural | Using _ -> Schema.Join.common_columns cond env.schema src.rsrc_schema
    | On _ | Default -> []
  in
  let schema = Schema.Join.join kind cond env.schema src.rsrc_schema in
  let equated a =
    if constrains a then Attr_refinement.not_null (Qualified_attr.of_attr a) else Attr_refinement.empty in
  let inherited =
    List.concat_map (fun (col, referenced) ->
      [ Attr_refinement.inherit_meta ~constrains col ~referenced; equated col; equated referenced ])
      common_columns
  in
  let padded (source : aliased_source_parameter) = { source with rows = Padded_with_nulls } in
  let local_source_parameters =
    match kind with
    | Inner | Straight -> src.rsrc_source_parameters @ env.local_source_parameters
    | Left -> List.map padded src.rsrc_source_parameters @ env.local_source_parameters
    | Right -> src.rsrc_source_parameters @ List.map padded env.local_source_parameters
    | Full -> List.map padded src.rsrc_source_parameters @ List.map padded env.local_source_parameters
  in
  let env = { env with schema; local_source_parameters;
    attr_refinement = survives_padding (Attr_refinement.keep_all (env.attr_refinement :: inherited)) } in
  let params = params @ src.rsrc_params in
  match cond with
  | Default | Natural | Using _ -> env, params, annotations
  | On e ->
    let env = { env with attr_refinement = Attr_refinement.add env.attr_refinement
      (survives_padding (narrow_columns ~resolve:(resolve_column_opt ~env) ~constrains e)) } in
    (* TODO should use final schema (same as tables)? *)
    let (p, cond_annotations) = get_params { env with set_tyvar_strict = true } e in
    env, params @ p, merge_stmt_annotations annotations cond_annotations

and join env ({ From.base; joins } as from) =
  assert (env.schema = []);
  if List.exists (fun src -> src.rsrc_source_parameters <> []) (From.sources from) then
    List.iter (fun { From.cond; pos; _ } ->
      match cond with
      | Schema.Join.Natural | Using _ ->
        failed ~at:pos "NATURAL JOIN and JOIN ... USING are not supported with source parameters, use ON"
      | On _ | Default -> ()) joins;
  let all_tables = base.rsrc_tables @ List.concat_map (fun j -> j.From.src.rsrc_tables) joins in
  let env = { env with tables = env.tables @ all_tables; schema = base.rsrc_schema;
    local_source_parameters = base.rsrc_source_parameters;
    outer_source_parameters = List.filter (fun (outer : aliased_source_parameter) ->
      not (List.exists (fun source ->
        let table, _ = source_table_columns source in
        String.equal table.tn outer.alias.tn) all_tables)) env.outer_source_parameters } in
  List.fold_left do_join (env, base.rsrc_params, no_stmt_annotations) joins


and params_of_assigns env ss =
  let exprs = resolve_column_assignments ~env ss in
  get_params_l env exprs

and get_params_of_res_expr env e =
  let rec loop (acc, annotations) e =
    match e with
    | ResSelect (_, p, select_annotations) ->
      List.rev p @ acc, merge_stmt_annotations select_annotations annotations
    | ResCase { value = { case; branches; else_; result_type }; pos } ->
      let annotations =
        match result_type with
        | Some t ->
          { annotations with
            expr_types = { value = t; pos } :: annotations.expr_types }
        | None -> annotations
      in
      let st = acc, annotations in
      let st = Stdlib.Option.fold ~none:st ~some:(loop st) case in
      let st = List.fold_left (fun st { when_; then_ } -> loop (loop st when_) then_) st branches in
      Stdlib.Option.fold ~none:st ~some:(loop st) else_
    | ResParam (p, m) -> Single (p, m) :: acc, annotations
    | ResOptionActions { choice_id; res_choice; pos; kind } ->
      let (vars, annotations) = vars_of annotations res_choice in
      OptionActionChoice (choice_id, vars, pos, kind) :: acc, annotations
    | ResInTupleList { param_id; res_in_tuple_list = ResTyped types; kind; pos } ->
      TupleList (param_id, Where_in { value = (types, kind); pos }) :: acc, annotations
    | ResInparam (p, m) -> SingleIn (p, m) :: acc, annotations
    | ResFun { parameters; kind; fn_pos; ret; over = _ } ->
      let (p1, annotations) =
        match kind with
        | Agg (With_order { order; _ }) ->
          let (p, order_annotations) = params_of_order order [] env in
          List.rev p, merge_stmt_annotations order_annotations annotations
        | _ -> [], annotations
      in
      let annotations =
        match ret with
        | Some t ->
          { annotations with
            expr_types = { value = t; pos = fn_pos } :: annotations.expr_types }
        | None -> annotations
      in
      let (acc, annotations) = List.fold_left loop (acc, annotations) parameters in
      p1 @ acc, annotations
    | ResInTupleList _
    | ResValue _ -> acc, annotations
    | ResInChoice (param, kind, e) ->
      let (vars, annotations) = vars_of annotations e in
      ChoiceIn { param; kind; vars } :: acc, annotations
    | ResChoices (p, l) ->
      let (annotations, ctors) =
        List.fold_left_map (fun annotations c ->
          match c.body with
          | None -> annotations, Simple { c with body = None }
          | Some e ->
            let (vars, annotations) = vars_of annotations e in
            annotations, Simple { c with body = Some vars })
          annotations l
      in
      Choice (p, ctors) :: acc, annotations
  and vars_of annotations e =
    let (vars, next_annotations) = get_params_of_res_expr env e in
    vars, merge_stmt_annotations next_annotations annotations
  in
  let (vars, annotations) = loop ([], no_stmt_annotations) e in
  List.rev vars, annotations

and params_of_order order final_schema env =
  merge_params @@ List.map
    (fun (order, direction) ->
       let env = { env with schema = update_schema_with_aliases env.schema final_schema ;  } in
       let (p1, annotations) = get_params_l { env with is_order_by = true } [ order ] in
       let p2 =
         match direction with
         | None | Some `Fixed -> []
         | Some (`Param p) -> [Choice (p,[Verbatim ("ASC","ASC");Verbatim ("DESC","DESC")])]
       in
       p1 @ p2, annotations)
    order

and ensure_res_expr = function
  | Value x -> ResValue x.collated
  | Param (x, m) -> ResParam (make_param ~id:x.id ~typ:(Source_type.to_infer_type x.typ), m)
  | Inparam (x, m) -> ResInparam (make_param ~id:x.id ~typ:(Source_type.to_infer_type x.typ), m)
  | Case { value = { case; branches; else_ }; pos } ->
    let res_case = Option.map ensure_res_expr case in
    let res_branches = List.map (fun { Sql.when_; then_ } ->
      { when_ = ensure_res_expr when_; then_ = ensure_res_expr then_ }
    ) branches in
    let res_else = Option.map ensure_res_expr else_ in
    ResCase {
      value = {
        case = res_case; branches = res_branches; else_ = res_else;
        result_type = None
      };
      pos
    }
  | InTupleList { value = { param_id; _ }; _ } -> failed ~at:param_id.pos "ensure_res_expr InTupleList TBD"
  | Choices (p,_) -> failed ~at:p.pos "ensure_res_expr Choices TBD"
  | InChoice (p,_,_) -> failed ~at:p.pos "ensure_res_expr InChoice TBD"
  | Column _ | Of_values _ -> fail "Not a simple expression"
  | Fun { kind; _ } when Sql.is_grouping kind -> fail "Grouping function not allowed in simple expression"
  | Fun { kind; parameters; over; fn_pos; _ } ->
     ResFun { kind = source_fun_kind_to_infer kind; parameters = List.map ensure_res_expr parameters; over; fn_pos; ret = None } (* FIXME *)
  | SelectExpr _ -> failwith "not implemented : ensure_res_expr for SELECT"
  | OptionActions _ -> fail "BoolChoice is used in WHERE expr only"

and eval_nested env nested =
  (* nested selects generate new fresh schema in scope, cannot refer to outer schema,
    but can refer to attributes of tables through `tables` *)
  let env = { env with schema = []; attr_refinement = Attr_refinement.empty;
    local_source_parameters = []; outer_source_parameters = env.local_source_parameters @ env.outer_source_parameters } in
  (* FIXME resolved table schema depends on join (nullability with left), this is resolving too early *)
  match nested with
  | Some (t,l) ->
    let resolve = resolve_source env in
    let from = {
      From.base = resolve t;
      joins = List.map (fun loc ->
        let (x,jt,jc) = loc.value in
        { From.src = resolve x; kind = jt.value; cond = jc; pos = loc.pos }) l;
    } in
    let env, params, annotations = join env from in
    env, params, Some from, merge_stmt_annotations (From.annotations from) annotations
  | None -> env, [], None, no_stmt_annotations

and eval_select ~order env { source_pos; columns; from; where; group; having; } =
  let is_passthrough = columns <> [] && List.for_all (fun c -> match c.value with All | AllOf _ -> true | Expr _ -> false) columns in
  let child_scope =
    match env.scope with
    | (Top_level | From_passthrough) when is_passthrough -> From_passthrough
    | Top_level | From_passthrough | Subquery -> Subquery
  in
  let (from_env, p2, resolved_from, from_annotations) =
    eval_nested { env with scope = child_scope } from
  in
  if from_env.local_source_parameters <> [] then
    List.iter (fun c ->
      match c.value with
      | All -> failed ~at:c.pos "SELECT * cannot expand a source parameter, list the columns explicitly"
      | AllOf t when List.exists (fun (source : aliased_source_parameter) -> String.equal source.alias.tn t.tn) from_env.local_source_parameters ->
        failed ~at:c.pos "%s.* cannot expand a source parameter, list the columns explicitly" t.tn
      | AllOf _ | Expr _ -> ()) columns;
  let env = { from_env with scope = env.scope } in
  let env = { env with query_has_grouping = List.length group > 0 } in
  let narrow = Option.map_default (narrow_columns ~resolve:(resolve_column_opt ~env) ~constrains:(const true)) Attr_refinement.empty in
  let grouping_keys = Qualified_attr.Set.of_list @@
    List.filter_map (fun e -> Option.map Qualified_attr.of_attr (as_column ~env e)) group
  in
  let narrow_having having =
    Attr_refinement.restrict_not_null (fun k -> Qualified_attr.Set.mem k grouping_keys) (narrow having) in
  let env = { env with attr_refinement =
    Attr_refinement.keep_all [ env.attr_refinement; narrow where; narrow_having having ] } in
  let projection, dynamic_aliases = make_dynamic_select ~env columns in
  let final_schema, result_aliases =
    infer_schema env projection
  in
  let result_aliases =
    let locate field =
      List.find_map (fun (field_id, alias) ->
        if Sql.equal_param_id field.Sql.field_id field_id
        then Some alias
        else None)
        dynamic_aliases
      |> Option.map (fun alias ->
        let attr = field.Sql.field_attr.Schema.Source.Attr.attr in
        { value = { attr with name = alias.value }; pos = alias.pos })
    in
    let dynamic =
      List.concat_map (function
        | AttrWithSources _ -> []
        | DynamicWithSources (_, fields) -> List.filter_map locate fields)
        final_schema
    in
    result_aliases @ dynamic
  in
  let final_schema =
    match child_scope with
    | From_passthrough -> final_schema @ From.dynamic_columns resolved_from
    | Top_level | Subquery -> final_schema
  in
  let final_schema' = List.concat_map (function
    | AttrWithSources { value; _ } -> [value]
    | DynamicWithSources (_, l) -> List.map (fun f -> f.Sql.field_attr) l
  ) final_schema in
  (* use schema without aliases here *)
  let (p1, column_annotations) = get_params_of_columns env projection in
  let env, (p3, where_annotations) =
    let where_params env = get_params_opt { env with set_tyvar_strict = true } where in
    (* Some dialects support aliasing *)
    if Dialect.Semantic.is_where_aliases_dialect () then
      let env = { env with schema = make_unique (Schema.Join.cross env.schema final_schema') } in
      env, where_params env
    else
      let sourced = { env with schema = List.filter (fun i -> i.Schema.Source.Attr.sources <> []) env.schema } in
      env, where_params sourced
  in
  (* ORDER BY, HAVING, GROUP BY allow have column without explicit referring to source if it's specified in SELECT *)
  let env = { env with schema = update_schema_with_aliases env.schema final_schema' } in
  let cardinality =
    (* [visible] are the tables joined so far, latest first; [keyed] is the position of the one that
       matches at most one row once [cond] binds its whole PK/UNIQUE to values fixed before it *)
    let key_joins_keep_at_most_one_row { From.base; joins } where =
      let instance src =
        Stdlib.Option.bind src.rsrc_physical_table (fun (table : join_source) ->
          match Tables.find_stored table.table with
          | Some ({ tbl_key_tracking = Tracked_keys; _ } as stored) ->
            Some (join_source_name table, Schema.Source.to_schema src.rsrc_schema, stored)
          | Some { tbl_key_tracking = Untracked_key_change; _ } | None -> None)
      in
      let bound visible ~keyed ~attrs cond =
        binds_unique_key ~keys:(unique_keys attrs) cond ~column:(fun { cname; tname; cpos = _ } ->
          visible
          |> List.mapi (fun index (name, attrs, stored) ->
            if Option.map_default (equal_table_name name) true tname
            then List.map (fun (attr : attr) -> index, attr.name, Tables.declared_type stored ~column_name:attr.name)
                   (Schema.find_by_name attrs cname)
            else [])
          |> List.concat
          |> (function
            | [ index, name, declared ] when index = keyed -> `Keyed (name, declared)
            | [ index, _, declared ] when index > keyed -> `Fixed declared
            | [] | [ _ ] | _ :: _ :: _ -> `Unknown))
      in
      Option.map_default (fun ((_, base_attrs, _) as base) ->
        let rec joined visible = function
          | [] -> bound visible ~keyed:(List.length visible - 1) ~attrs:base_attrs where
          | { From.src; kind = Inner | Left; cond = On e; pos = _ } :: rest ->
            Option.map_default (fun ((_, attrs, _) as right) ->
              let visible = right :: visible in
              bound visible ~keyed:0 ~attrs e && joined visible rest) false (instance src)
          | { kind = Inner | Left | Right | Full | Straight; cond = On _ | Default | Natural | Using _; _ } :: _ -> false
        in
        joined [base] joins) false (instance base)
    in
    let may_expand_row =
      List.filter_map (fun c -> match c.value with Expr ({ value; _ }, _) -> Some value | All | AllOf _ -> None) projection
      @ group @ List.map fst order
      |> List.exists (expr_exists (function
        | Fun { callee; _ } -> (match Dialect.Semantic.call_rows callee with `Any_number -> true | `One -> false)
        | Value _ | Param _ | Inparam _ | Choices _ | InChoice _ | SelectExpr _ | Column _
        | InTupleList _ | OptionActions _ | Case _ | Of_values _ -> false))
    in
    match from, where with
    | _ when may_expand_row ->
      `Nat
    | None, None ->
      `One
    | None, Some _ ->
      `Zero_one
    | Some _, _ when group = [] && exists_grouping projection && not (exists_windowing projection) ->
      `One
    | Some ((`Table t, _), []), Some w when matches_at_most_one_row ~env ~from:resolved_from { Sql.table = t; alias = None } w ->
      `Zero_one
    | Some (_, _ :: _), Some w
      when Option.map_default (fun from -> key_joins_keep_at_most_one_row from w) false resolved_from ->
      `Zero_one
    | Some _, _ ->
      `Nat
  in
  let (p4, group_annotations) = get_params_l env group in
  let (p5, having_annotations) = get_params_opt env having in
  let final_schema, p2 =
    Table_elimination.eliminate ~env ~from:resolved_from ~columns ~where ~group ~having ~order final_schema p2
  in
  let annotations =
    List.fold_left merge_stmt_annotations no_stmt_annotations
      [ from_annotations; column_annotations; where_annotations; group_annotations;
        having_annotations ]
  in
  let annotations =
    { annotations with
      result_aliases = result_aliases @ annotations.result_aliases }
  in
  let annotations =
    match source_pos with
    | None -> annotations
    | Some pos ->
      let (src_tbls, table_aliases) =
        match resolved_from with
        | Some from ->
          let sources = From.sources from in
          List.concat_map (fun src -> src.rsrc_tables) sources,
          List.concat_map (fun src -> src.rsrc_aliases) sources
        | None -> [], []
      in
      { annotations with
        select_scopes =
          { pos; src_tbls; cte_tables = env.ctes; table_aliases }
          :: annotations.select_scopes }
  in
  final_schema, p1 @ p2 @ p3 @ p4 @ p5, env, cardinality, annotations

(** @return final schema, params and tables that can be referenced by outside scope *)
and resolve_source env ((kind, alias) as source) =
  let r = eval_source env source in
  let aliases =
    match alias with
    | None -> []
    | Some { Sql.table_name; _ } ->
      let table = match kind with `Table t -> Some t | `Select _ | `Nested _ | `ValueRows _ | `SourceParameter _ -> None in
      [ { alias = table_name; target = table } ]
  in
  { r with rsrc_aliases = aliases; rsrc_annotations = {
      r.rsrc_annotations with
      src_tbls = r.rsrc_tables @ r.rsrc_annotations.src_tbls;
      table_aliases = aliases @ r.rsrc_annotations.table_aliases;
    } }

and eval_source env (x, alias) =
  let resolve_schema_with_alias schema = begin match alias with
    | Some { table_name = { value = table_name; _ }; column_aliases = Some col_schema } ->
      let schema = Schema.compound (Schema.Source.of_schema col_schema) schema in
      schema, [Table_columns (table_name, Schema.Source.to_schema schema)]
    | Some { table_name = { value = table_name; _ }; column_aliases = None } ->
      let schema = List.map (fun i -> { i with Schema.Source.Attr.sources = table_name :: i.Schema.Source.Attr.sources }) schema in
      schema, [Table_columns (table_name, Schema.Source.to_schema schema)]
    | None -> schema, []
  end in
  match x with
  | `SourceParameter id ->
    let name =
      match id.value with
      | Some name -> { id with value = name }
      | None -> failed ~at:id.pos "source parameter must be named"
    in
    let alias =
      match alias with
      | Some { table_name; column_aliases = None } -> table_name.value
      | Some { table_name; column_aliases = Some _ } ->
        failed ~at:table_name.pos "column aliases are not supported for source parameters"
      | None -> failed ~at:id.pos "source parameter @%s requires an alias: FROM @%s AS alias" name.value name.value
    in
    begin match env.relation_binding with
    | Outside_select -> failed ~at:id.pos "source parameters are supported only in SELECT statements"
    | Inside_recursive_cte -> failed ~at:id.pos "source parameters are not supported inside recursive CTEs"
    | Open _ -> ()
    end;
    { rsrc_schema = [];
      rsrc_params = [SourceParameter name];
      rsrc_tables = [Pending_source_parameter { alias; name = name.value }]; rsrc_aliases = [];
      rsrc_dynamic = []; rsrc_physical_table = None;
      rsrc_annotations = no_stmt_annotations;
      rsrc_source_parameters = [ { alias; parameter = name.value; rows = Every_row } ] }
  | `Select select ->
    let (s, p, _, annotations) = eval_select_full env select in
    let alias_tn = Option.map (fun { table_name; _ } -> table_name.value) alias in
    let add_alias attr =
      { attr with
        Schema.Source.Attr.sources =
          Stdlib.Option.to_list alias_tn @ attr.Schema.Source.Attr.sources }
    in
    let s, dyn = List.partition_map (function
      | AttrWithSources { value; _ } -> Left (add_alias value)
      | DynamicWithSources (p, cols) ->
        Right (DynamicWithSources (p, List.map (fun f -> { f with Sql.field_attr = add_alias f.Sql.field_attr }) cols))
    ) s in
    let s, tables = resolve_schema_with_alias s in
    { rsrc_schema = s; rsrc_params = p; rsrc_tables = tables; rsrc_aliases = [];
      rsrc_dynamic = dyn; rsrc_physical_table = None;
      rsrc_annotations = annotations; rsrc_source_parameters = [] }
  | `Nested from ->
    let (env, p, from_, annotations) = eval_nested env (Some from) in
    let s, _ = infer_schema env [dummy_loc All] in
    if Option.is_some alias then fail "No alias allowed on nested tables";
    let s = attrs_only "Nested source cannot have dynamic columns" s in
    { rsrc_schema = s; rsrc_params = p; rsrc_tables = env.tables; rsrc_aliases = [];
      rsrc_dynamic = From.dynamic_columns from_; rsrc_physical_table = None;
      rsrc_annotations = annotations;
      rsrc_source_parameters = env.local_source_parameters }
  | `Table s ->
    let (name,s) = Tables_with_derived.get ~env s in
    let is_cte = List.exists (fun (n, _) -> n = name) env.ctes in
    let alias_tn = Option.map (fun { table_name; _ } -> table_name.value) alias in
    let sources = name :: Stdlib.Option.to_list alias_tn in
    let s3 = List.map (fun attr -> { Schema.Source.Attr.attr; sources }) s  in
    { rsrc_schema = s3; rsrc_params = [];
      rsrc_tables = List.map (fun name -> Table_columns (name, s)) sources; rsrc_aliases = [];
      rsrc_dynamic = [];
      (* positional column aliases are not applied above, the columns still go by their table names *)
      rsrc_physical_table =
        if is_cte || Option.is_some (Stdlib.Option.bind alias (fun a -> a.column_aliases)) then None
        else Some { Sql.table = name; alias = alias_tn };
      rsrc_annotations = no_stmt_annotations; rsrc_source_parameters = [] }
  | `ValueRows { row_constructor_list; row_order; row_limit; } ->
    (*
      The columns of the table output from VALUES have the implicitly
      named columns column_0, column_1, column_2, and so on
      https://dev.mysql.com/doc/refman/8.4/en/values.html
    *)
    let exprs_to_cols =
      List.mapi (fun idx e ->
        let alias = dummy_loc (Printf.sprintf "column_%d" idx) in
        dummy_loc (Expr (dummy_loc e, Some alias))
      )
    in
    let dummy_select exprs =
      { source_pos = None; columns = exprs_to_cols exprs; from = None;
        where = None; group = []; having = None }
    in
    let (s, p, annotations) = match row_constructor_list with
      | RowExprList [] -> fail "Each row of a VALUES clause must have at least one column"
      | RowExprList (exprs :: xs) ->
        let unions = List.map (fun exprs -> `Union, dummy_select exprs ) xs in
        let select = dummy_select exprs in
        let select_complete = { select = select, unions; order=row_order; limit=row_limit; select_row_locking = None } in
        let (s, p, _, annotations) = eval_select_full env { select_complete; cte = None } in
        let s = attrs_only "VALUES cannot have dynamic columns" s in
        s, p, annotations
      | RowParam { id; types; values_start_pos } ->
        Schema.Source.of_schema (List.map (fun t -> make_attribute' "" (Source_type.to_infer_type t)) types),
          [ TupleList (id, ValueRows { types = List.map Source_type.to_infer_type types; values_start_pos }) ],
          no_stmt_annotations
    in
    let s, tables = resolve_schema_with_alias s in
    { rsrc_schema = s; rsrc_params = p; rsrc_tables = tables; rsrc_aliases = [];
      rsrc_dynamic = []; rsrc_physical_table = None;
      rsrc_annotations = annotations; rsrc_source_parameters = [] }


and eval_select_full env { select_complete; cte } =
  let (ctes, p1, cte_annotations) =
    Stdlib.Option.fold ~none:([], [], no_stmt_annotations) ~some:(eval_cte ~relation_binding:env.relation_binding) cte in
  let env = { env with ctes = ctes @ env.ctes } in
  let (s, p2, kind, annotations) =
    eval_select_complete ~order:select_complete.order env select_complete
  in
  s, p1 @ p2, kind, merge_stmt_annotations cte_annotations annotations

and eval_select_complete ?(order = []) ?(compound_env = fun env _ -> env) env stmt =
  let (s1, p1, env, cardinality, annotations) = eval_select ~order env (fst stmt.select) in
  let (s, p, kind, other_annotations) =
    eval_compound ~env:(compound_env env s1) (p1, s1, cardinality, stmt) in
  s, p, kind, merge_stmt_annotations annotations other_annotations

and eval_cte ~relation_binding { cte_items; is_recursive } =
  let open Schema.Source in
  List.fold_left begin fun (acc_ctes, acc_vars, acc_annotations) cte ->
    let env = { empty_env with ctes = acc_ctes; scope = Subquery;
      relation_binding = if is_recursive then Inside_recursive_cte else relation_binding } in
    let table_name = make_table_name cte.cte_name.value in
    let a1 = Schema.Source.of_schema in
    let s1, p1, _kind, annotations =
      if is_recursive then
      begin
        match cte.stmt with
        | CteInline ({ select = select, other; _ } as stmt) ->
          let other = other |> List.map begin fun cmb ->
            match fst cmb with
            | #cte_supported_compound_op -> cmb
            | `Except | `Intersect ->
              fail "%s: Recursive table reference in EXCEPT or INTERSECT operand is not allowed in CTEs" cte.cte_name.value
          end
          in
          let stmt = { stmt with select = select, other } in
          let self_cte env s1 =
            let s1 = attrs_only "Recursive CTEs cannot have dynamic columns" s1 in
            let s2 = Schema.compound (Stdlib.Option.fold ~none:s1 ~some:a1 cte.cols) s1 in
            { env with ctes = (table_name, to_schema s2) :: env.ctes }
          in
          eval_select_complete ~compound_env:self_cte env stmt
        | CteSharedQuery _ -> fail "Recursive CTEs with shared query currently are not supported"
      end
      else (
        match cte.stmt with
        | CteInline stmt -> eval_select_complete env stmt
        | CteSharedQuery shared_query_name ->
          let stmt = (Shared_queries.get shared_query_name.value).select in
          let s1, p1, kind, _ = eval_select_full env stmt in
          if source_parameter_occurrences p1 <> [] then
            failed ~at:shared_query_name.pos "source parameters of a reusable query used as a CTE are not supported";
          s1, [SharedVarsGroup (p1, shared_query_name)], kind, no_stmt_annotations
      )
    in
    let s1 = attrs_only "Recursive CTEs cannot have dynamic columns" s1 in
    let s2 = Schema.compound (Option.map_default a1 s1 cte.cols) s1 in
    let table = (table_name, to_schema s2) in
    let positions =
      match cte.stmt with
      | CteInline { select = ({ columns; _ }, _); _ } ->
        List.filter_map (function
          | { value = Expr (e, _); _ } -> Some e.pos
          | { value = (All | AllOf _); _ } -> None) columns
      | CteSharedQuery _ -> []
    in
    let annotations =
      { annotations with
        cte_defs = annotations.cte_defs @ [ ({ cte.cte_name with value = table }, positions) ] }
    in
    table :: acc_ctes, acc_vars @ p1,
    merge_stmt_annotations acc_annotations annotations end
  ([], [], no_stmt_annotations) cte_items

and eval_compound ~env result =
  let (p1, s1, cardinality, stmt) = result in
  let { select=(_select, other); order; limit; _; } = stmt in
  let other = List.map snd other in
  let results = List.map (eval_select ~order:[] env) other in
  let (s2l, p2l) = List.split (List.map (fun (s, p, _, _, _) -> s, p) results) in
  let annotations =
    List.fold_left (fun annotations (_, _, _, _, next) ->
      merge_stmt_annotations annotations next)
      no_stmt_annotations results
  in
  let cardinality = if other = [] then cardinality else `Nat in
  (* ignoring tables in compound statements - they cannot be used in ORDER BY *)
  let final_schema =
    if other = [] then s1
    else (
      (* TODO: next step is to support it for UNIONS (but if it's possible to control it) *)
      let msg = "Union/Except/Intersect doesn't support dynamic columns" in
      let first = located_attrs_only msg s1 in
      let supertype a b =
        let as_column = Source_parameter.unified env.relation_binding Upper_bound [ a; b ] in
        Type.supertype (as_column a) (as_column b)
      in
      List.fold_left (Schema.compound ~supertype) (List.map (fun column -> column.value) first) (List.map (attrs_only msg) s2l)
      |> List.map2 (fun column value -> AttrWithSources { column with value }) first
    )
  in
  let (p3, order_annotations) =
    let schema = List.concat_map (function
      | AttrWithSources { value; _ } -> [value]
      | DynamicWithSources (_, a) -> List.map (fun f -> f.Sql.field_attr) a
    ) final_schema in
    params_of_order order schema env in
  let (p4,limit1) = match limit with Some (p,x) -> List.map (fun p ->
    Single (make_param ~id:p.id ~typ:(Source_type.to_infer_type p.typ), Meta.empty())) p, x | None -> [],false in
  (* Schema.check_unique schema; *)
  let cardinality =
    if limit1 && cardinality = `Nat then `Zero_one
    else cardinality in
  final_schema, (p1 @ List.flatten p2l @ p3 @ p4 : var list), Stmt.Select cardinality,
  merge_stmt_annotations annotations order_annotations

let update_tables ~env sources ss w =
  let schema = Schema.cross_all @@ List.map (fun src -> src.rsrc_schema) sources in
  let p0 = List.flatten @@ List.map (fun src -> src.rsrc_params) sources in
  let tables = List.flatten @@ List.map (fun src -> src.rsrc_tables) sources in (* TODO assert equal duplicates if not unique *)
  let env = { env with tables; schema; } in
  let (p1, assign_annotations) = params_of_assigns env ss in
  let (p2, where_annotations) = get_params_opt { env with set_tyvar_strict = true } w in
  let source_annotations =
    List.fold_left (fun annotations src ->
      merge_stmt_annotations annotations src.rsrc_annotations)
      no_stmt_annotations sources
  in
  p0 @ p1 @ p2,
  List.fold_left merge_stmt_annotations source_annotations [ assign_annotations; where_annotations ]

let annotate_select select attrs =
  let (select1,compound) = select.select in
  let apply_to_columns cols attrs =
    let rec loop acc cols attrs =
      match cols, attrs with
      | [], [] -> List.rev acc
      | ({ value = (All | AllOf _); _ }) :: _, _ -> fail "Asterisk not supported"
      | { value = Expr (loc, name); pos = col_pos } :: cols, a :: attrs ->
        let e = push_meta ~meta_of:(const None) a.meta loc.value in
        let t = a.domain in
        loop ({ value = Expr ({ loc with value = Fun { fn_name = "insert_select"; kind = (F (Typ t, [Typ t])); parameters = [e]; over = None; fn_pos = loc.pos; callee = Builtin_syntax } }, name); pos = col_pos } :: acc) cols attrs
      | _, [] | [], _ -> fail "Select cardinality doesn't match Insert"
    in
    loop [] cols attrs
  in
  let select1' = { select1 with columns = apply_to_columns select1.columns attrs } in
  let compound' = List.map (fun (op, sel) -> (op, { sel with columns = apply_to_columns sel.columns attrs })) compound in
  { select with select = (select1', compound') }

let resolve_on_conflict_clause ~env tn' = Option.map_default (function
  | {value = On_conflict { action; attrs; }; _ } ->
    let names = List.map (fun attr -> attr.cname) attrs in
    let composite_primary_key = Constraint.make_composite_primary names in
    let composite_unique = Constraint.make_composite_unique names in
    List.iter (fun col ->
      let resolved = resolve_column ~env col in
      if (Constraints.disjoint (Constraints.of_list [
        Unique; PrimaryKey;
        composite_primary_key;
        composite_unique
      ]) resolved.attr.extra ) then
        fail "Schema Error: ON CONFLICT clause (%s) does not match the PRIMARY KEY or UNIQUE constraint for column: %s"
          (names |> String.concat ", ")
          col.cname
    ) attrs;
    begin match action with
    | Do_nothing -> []
    | Do_update values ->
        let ss = List.map (function
          (*
            The SET and WHERE clauses in ON CONFLICT DO UPDATE have access
            to the existing row using the table's name (or an alias),
            and to rows proposed for insertion using the special excluded table.
            From our perspective, it is the same as accessing the table into which we write.
          *)
         | col, RegularExpr (Column { collated = { cname ; tname = Some { tn = "excluded"; db }; cpos }; collation }) ->
          col, RegularExpr(Column { collated = { cname; tname = Some { tn = tn'; db }; cpos }; collation })
         | e -> e
        ) values in
        ss
    end
  | { value = On_duplicate { assignments; }; _ } -> assignments
) []

let with_constraints attrs constraints : Schema.t =
  let constraints_table : (string, Constraints.t) Hashtbl.t = Hashtbl.create (List.length attrs) in
  let inherited : (string, Meta.t option) Hashtbl.t = Hashtbl.create (List.length attrs) in
  constraints |> List.iter begin function
    | `Foreign { Sql.fk_cols = cols; fk_ref_table = table; fk_ref_cols = refs } ->
      let referenced = Tables.with_stored table [] (fun t -> t.columns) in
      let refs = match refs with [] -> Tables.get_primary_key_columns referenced | refs -> refs in
      if List.compare_lengths cols refs = 0 then
        List.iter2 (fun col name ->
          let meta =
            Stdlib.Option.bind (Tables.find_column ~name referenced)
              (fun (c : Tables.column) -> Meta.declared (Meta.of_domain c.attr.meta))
          in
          Hashtbl.replace inherited col (Meta.common (Hashtbl.find_default inherited col meta) meta)
        ) cols refs
    | `Primary _ | `Unique _ | `Check _ -> ()
  end;
  List.iter (fun attr ->
    Hashtbl.replace constraints_table attr.name attr.extra
  ) attrs;
  let add_constraint cols cst =
    List.iter (fun col ->
      match Hashtbl.find_opt constraints_table col with
      | None -> fail "Schema Error: no such column: %s" col
      | Some existing -> Hashtbl.replace constraints_table col (Constraints.add cst existing)
    ) cols
  in
  List.iter (function
    | `Primary ([], _) -> fail "Schema Error: PRIMARY KEY must have at least one column"
    | `Unique (_, [], _) -> fail "Schema Error: UNIQUE constraint must have at least one column"
    | `Primary (cols, _) ->
      add_constraint cols (Tables.grouped_constraint ~single:Constraint.PrimaryKey ~composite:Constraint.make_composite_primary cols)
    | `Unique (_, cols, _) ->
      add_constraint cols (Tables.grouped_constraint ~single:Constraint.Unique ~composite:Constraint.make_composite_unique cols)
    | `Foreign _ | `Check _ -> ()
  ) constraints;
  List.map (fun attr ->
    { attr with
      extra = Option.default attr.extra (Hashtbl.find_opt constraints_table attr.name);
      meta = Meta.merge_right (Meta.of_option (Hashtbl.find_default inherited attr.name None)) attr.meta }
  ) attrs


let rec eval ~relation_binding (stmt:Sql.stmt) =
  let open Stmt in
  let open Schema.Source in
  let open Attr in
  match stmt with
  | Create ({ value = name; _ } as located_name, Schema { schema; constraints; indexes }) ->
      let attrs = List.map Alter_action_attr.to_attr schema in
      let attrs = with_constraints attrs constraints in
      let columns = List.map2 Tables.column_of_definition schema attrs in
      Tables.create name ~columns ~indexes ~constraints;
      [], [], Create name,
      { no_stmt_annotations with
        table_defs = [ located_name, List.map (fun (c : Alter_action_attr.t) -> c.name) schema ] }
  | Create (located_name, Like source) ->
      let stored_source = Tables.get_stored source in
      let schema = List.map Alter_action_attr.from_attr (Tables.get_schema source) in
      let created = eval ~relation_binding (Create (located_name, Schema { schema; constraints = []; indexes = [] })) in
      (* the attributes above keep the type kind, not the declared type *)
      Tables.alter located_name.value (fun t ->
        { t with
          tbl_key_tracking = stored_source.tbl_key_tracking;
          columns = List.map (fun (c : Tables.column) ->
            { c with declared = Tables.declared_type stored_source ~column_name:(Tables.col_name c) }) t.columns });
      created
  | Create ({ value = name; _ } as located_name, Select { value=select; _ }) ->
      let (schema, params, _, annotations) = eval_select_full empty_env select in
      let schema = attrs_only "CREATE TABLE AS SELECT cannot have dynamic columns" schema in
      (* the new table gets the rows of the SELECT, not the keys of its sources *)
      let column (attr : attr) =
        let extra =
          Constraints.filter (function
            | Constraint.PrimaryKey | Unique | Composite _ -> false
            | NotNull | Null | Autoincrement | OnConflict _ | WithDefault -> true)
            attr.extra
        in
        { (Tables.column_of_attr { attr with extra }) with declared = Declared_type.of_query_column attr }
      in
      Tables.add_columns (name, List.map column (to_schema schema));
      [], params, Create name,
      { annotations with table_defs = (located_name, []) :: annotations.table_defs }
  | Alter { alter_table = name; alter_actions = actions; _ } ->
      List.iter (function
      | `Add (col,pos) ->
        Tables.alter_add name ~col:(Tables.column_of_definition col (Alter_action_attr.to_attr col)) ~pos
      | `Drop col ->
        Tables.alter_drop name ~col
      | `Change (oldcol,col,pos) ->
        Tables.alter_change name ~oldcol ~col:(Tables.column_of_definition col (Alter_action_attr.to_attr col)) ~pos
      | `RenameColumn (oldcol,newcol) ->
        Tables.rename_column name ~old_name:oldcol ~new_name:newcol
      | `RenameTable new_name ->
        Tables.rename name new_name
      | `DropPrimaryKey ->
        Tables.drop_primary_key name
      | `AddPrimaryKey (cols, _) ->
        Tables.add_primary_key name ~cols
      | `AlterColumnPG (col_name, change) ->
        Tables.alter_column_pg name ~col_name change.value
      | `AddIndex { add_idx_name = Some index_name; add_idx_kind = kind; add_idx_cols = cols; add_idx_options = _ } ->
        Tables.index_add name ~index_name ~kind ~cols
      | `AddIndex { add_idx_name = None; add_idx_kind = kind; add_idx_cols = cols; add_idx_options = _ } ->
        Tables.index_add_auto name ~kind ~cols
      | `DropIndex index_name ->
        Tables.index_drop name ~index_name
      | `RenameIndex (old_name, new_name) ->
        Tables.index_rename name ~old_name ~new_name
      | `DropConstraint _ ->
        (* constraint names are not kept, so the dropped one may be any PK/UNIQUE *)
        Tables.mark_untracked_key_change name
      | `AddConstraint _ | `AlterCheck _ | `Cache _ | `NoCache _
      | `DropPartition _ | `TruncatePartition _ | `TruncateAllPartitions | `ExchangePartition _ | `ReorganizePartition _
      | `AddPartition _ | `PartitionBy _ | `RemovePartitioning | `SetTiflashReplica _
      | `AutoIncrement _ | `AutoRandomBase _ | `AutoIdCache _ | `ShardRowIdBits _
      | `AlterIndexVisibility _ | `TableComment _ -> ()
      | `TtlOptions (opts, _) ->
        let expr, enabled, job_interval =
          List.fold_left (fun (expr, enabled, job_interval) -> function
            | `TtlSet (col, n, unit) -> Some (col, n, String.uppercase_ascii unit), enabled, job_interval
            | `TtlEnable v -> expr, Some (String.uppercase_ascii v <> "OFF"), job_interval
            | `TtlJobInterval v -> expr, enabled, Some v)
            (None, None, None) opts
        in
        let prev = Tables.get_ttl name in
        let ttl_enabled =
          Option.default (Option.map_default (fun (t : Tables.table_ttl) -> t.ttl_enabled) true prev) enabled
        in
        let ttl_job_interval =
          match job_interval with
          | Some _ -> job_interval
          | None -> Option.map_default (fun (t : Tables.table_ttl) -> t.ttl_job_interval) None prev
        in
        Tables.set_ttl name @@
          Option.map_default
            (fun (ttl_col, ttl_n, ttl_unit) -> Some { Tables.ttl_col; ttl_n; ttl_unit; ttl_enabled; ttl_job_interval })
            (Option.map (fun (t : Tables.table_ttl) -> { t with ttl_enabled; ttl_job_interval }) prev)
            expr
      | `RemoveTtl _ -> Tables.set_ttl name None
      | `Default_or_convert_to (cs, collation) ->
        let old = Tables.get_charset name in
        let collation =
          match Option.map (fun c -> c.value) collation with
          | Some _ as c -> c
          | None -> Stdlib.Option.bind old (fun o -> o.Tables.collation)
        in
        Tables.set_charset name { charset = cs; collation }
      | `TableCollation collation ->
        Option.may
          (fun (old : Tables.table_charset) -> Tables.set_charset name { old with collation = Some collation.value })
          (Tables.get_charset name)) actions;
      [], [], Alter [name], no_stmt_annotations
  | Rename l ->
    List.iter (fun (o,n) -> Tables.rename o n) l;
    [], [], Alter (List.map fst l), no_stmt_annotations (* to have sensible target for gen_xml *)
  | Drop name | DropView name ->
      Tables.drop name;
      [], [], Drop name, no_stmt_annotations
  | CreateIndex { ci_name; ci_table; ci_cols; ci_kind; ci_options = _ } ->
      let cols = List.map (fun x -> x.collated) ci_cols in
      Schema.project cols (Tables.get_schema ci_table) |> ignore;
      Tables.index_add ci_table ~index_name:ci_name ~kind:ci_kind ~cols;
      (* equality compares under the column collation, which an explicitly collated unique index need not share *)
      (match ci_kind with
       | Unique_idx when List.exists (fun c -> Option.is_some c.collation) ci_cols ->
         Tables.mark_untracked_key_change ci_table
       | Unique_idx | Plain_idx | Fulltext_idx | Spatial_idx -> ());
      [], [], CreateIndex ci_name, no_stmt_annotations
  | Insert { target=table; action=`Values (names, values); on_conflict_clause; _ } ->
    let expect = values_or_all table names in
    let t = Tables.get_schema table in
    let schema = Schema.Source.of_schema ~sources:[table] t in
    let env = { empty_env with tables = [Table_columns (Tables.get table)]; schema; } in
    begin match values with
    | None ->
      [], [], Insert (Some (Values, expect), table), no_stmt_annotations
    | Some values ->
      let vl = List.map List.length values in
      let cl = List.length expect in
      if List.exists (fun n -> n <> cl) vl then
        fail "Expecting %u expressions in every VALUES tuple" cl;
      (* pair up columns with inserted values *)
      let assigns = values |> List.map (fun tuple ->
        List.combine
        (List.map (fun a -> {cname=a.name; tname=None; cpos = dummy_pos}) expect)
        tuple
      ) in
      let resolved = List.concat_map (fun l ->
        let resolved = resolve_column_assignments ~env l in
        List.map2 (fun e (c, _) ->
          let (res, t) = resolve_types env e in
          let (params, annotations) = get_params_of_res_expr env res in
          c, params, get_or_failwith t, annotations
        ) resolved l
      ) assigns in
      (*
        DDL:
        -- [sqlgg] non_nullifiable=true
        col INT NULL

        INSERT with multiple VALUES:
        INSERT INTO t (col) VALUES
          (42),     -- col: Int (strict)
          (NULL),   -- col: Int? (nullable)
          (@param); -- col: Int? (inferred as nullable)

        Flow:
        DDL column type: Int?          (nullable from schema)
          ↓
        VALUES row 1:    Int           (strict literal)
        ....
          ↓
        Aggregated type: Int?          (nullable wins)
          ↓
        VALUES(col) type: Int?         (overall nullable)

        - ON DUPLICATE KEY UPDATE - this is part of UPDATE and should be checked then for non_nullifiable
        this is why we build env.insert_resolved_types
      *)
      List.iter (fun (c, _, t, _) ->
        match Hashtbl.find_opt env.insert_resolved_types c.cname with
        | None ->
          Hashtbl.add env.insert_resolved_types c.cname t
        | Some t0 ->
          Hashtbl.replace env.insert_resolved_types c.cname
          { t with Type.nullability = Type.common_nullability [t; t0] }
      ) resolved;
      let p1 = List.concat_map (fun (_, params, _, _) -> params) resolved in
      let value_annotations =
        List.fold_left (fun annotations (_, _, _, next) ->
          merge_stmt_annotations annotations next)
          no_stmt_annotations resolved
      in
      let conflict_assigns = resolve_on_conflict_clause ~env table.tn on_conflict_clause in
      let (params2, conflict_annotations) =
        params_of_assigns { env with is_update = true } conflict_assigns in
      [], p1 @ params2, Insert (None, table),
      merge_stmt_annotations value_annotations conflict_annotations
    end
  | Insert { target=table; action=`Param (names, param_id); on_conflict_clause; _ } ->
    let schema = Schema.Source.of_schema ~sources:[table] (Tables.get_schema table) in
    let env = { empty_env with tables = [Table_columns (Tables.get table)]; schema; } in
    let conflict_assigns = resolve_on_conflict_clause ~env table.tn on_conflict_clause in
    let expect = values_or_all table names in
    List.iter (fun a -> Hashtbl.add env.insert_resolved_types a.attr.name a.attr.domain ) schema;
    let (params2, annotations) =
      params_of_assigns { env with is_update = true } conflict_assigns
    in
    let params = [ TupleList (param_id, Insertion expect) ] in
    [], params @ params2, Insert (None, table), annotations
  | Insert { target=table; action=`Select (names, select); on_conflict_clause; _ } ->
    let expect = values_or_all table names in
    let env = { empty_env with tables = [Table_columns (Tables.get table)];
      schema = Schema.Source.of_schema ~sources:[table] (Tables.get_schema table);
    } in
    let select_complete = annotate_select select.select_complete expect in
    let select = { select with select_complete } in
    let (schema, params, _, annotations) = eval_select_full env select in
    let schema = attrs_only "INSERT ... SELECT cannot have dynamic columns" schema in
    ignore (Schema.compound
      (Schema.Source.of_schema expect)
      (Schema.Source.of_schema (Schema.Source.to_schema schema))); (* test equal types once more (not really needed) *)
    let conflict_assigns = resolve_on_conflict_clause ~env table.tn on_conflict_clause in
    List.iter2 (fun a1 a2 -> Hashtbl.add env.insert_resolved_types a2.name a1.attr.domain ) schema expect;
    let (params2, conflict_annotations) =
      params_of_assigns { env with is_update = true } conflict_assigns in
    [], params @ params2, Insert (None,table),
    merge_stmt_annotations annotations conflict_annotations
  | Insert { target=table; action=`Set ss; on_conflict_clause; _ } ->
    let env = { empty_env with tables = [Table_columns (Tables.get table)];
      schema = Schema.Source.of_schema ~sources:[table] (Tables.get_schema table);
    } in
    let (params, annotations, inferred) = match ss with
    | None -> [], no_stmt_annotations, Some (Assign, Tables.get_schema table)
    | Some ss ->
      let (params, annotations) = params_of_assigns env ss in
      params, annotations, None
    in
    let conflict_assigns = resolve_on_conflict_clause ~env table.tn on_conflict_clause in
    let (params2, conflict_annotations) =
      params_of_assigns { env with is_update = true } conflict_assigns in
    [], params @ params2, Insert (inferred,table),
    merge_stmt_annotations annotations conflict_annotations
  | Delete (table, where) ->
    let t = Tables.get table in
    let (p, annotations) = get_params_opt { empty_env with tables=[Table_columns t];
      schema = Schema.Source.of_schema ~sources:[fst t] (snd t);
      set_tyvar_strict = true
    } where in
    [], p, Delete [table], annotations
  | DeleteMulti (targets, tables, where) ->
    (* use dummy columns to verify targets match the provided tables  *)
    let select =
      ({ source_pos = None; columns = [dummy_loc All]; from = Some tables;
         where; group = []; having = None }, [])
    in
    let select_complete = { select; order = []; limit = None; select_row_locking = None } in
    let (_attrs, params, _, annotations) =
      eval_select_full empty_env {select_complete; cte=None }
    in
    [], params, Delete targets, annotations
  | Set (vars, stmt) ->
    let p =
      vars |> List.concat_map (fun (_k,e) ->
        match e with
        | Column _ -> [] (* this is not column but some db-specific identifier *)
        | _ ->
          let (params, _) = get_params_of_res_expr empty_env (ensure_res_expr e) in
          params)
    in
    begin match stmt with
    | None -> [], p, Other, no_stmt_annotations
    | Some stmt ->
      let (schema, p2, kind, annotations) = eval ~relation_binding:Source_parameter.Outside_select stmt in
      schema, p @ p2, kind, annotations
    end
  | Update (table,ss,w,o,lim) ->
    let f, s = Tables.get table in
    let env = { empty_env with is_update = true } in
    let r = Schema.Source.of_schema ~sources:[f] s in
    let tables = [Table_columns (f, s)] in
    let (params, annotations) =
      update_tables ~env [{ rsrc_schema = r; rsrc_params = [];
        rsrc_tables = tables; rsrc_aliases = []; rsrc_dynamic = [];
        rsrc_physical_table = Some { Sql.table = f; alias = None };
        rsrc_annotations = { no_stmt_annotations with src_tbls = tables };
        rsrc_source_parameters = [] }] ss w
    in
    let env = { env with schema = update_schema_with_aliases [] r; is_update = true } in
    let (p3, order_annotations) = params_of_order o [] { env with tables } in
    let lim = List.map (fun p -> make_param ~id:p.id ~typ:(Source_type.to_infer_type p.typ)) lim in
    [], params @ p3 @ List.map (fun p -> Single (p, Meta.empty())) lim, Update (Some table),
    merge_stmt_annotations annotations order_annotations
  | UpdateMulti (from,ss,w,o,lim) ->
    let env = { empty_env with is_update = true } in
    let src = resolve_source { env with scope = Subquery } ((`Nested from), None) in
    let (params, annotations) = update_tables ~env [src] ss w in
    let (p3, order_annotations) =
      params_of_order o [] { env with schema = src.rsrc_schema; tables = src.rsrc_tables } in
    let lim = List.map (fun p -> make_param ~id:p.id ~typ:(Source_type.to_infer_type p.typ)) lim in
    [], params @ p3 @ List.map (fun p -> Single (p, Meta.empty())) lim, Update None,
    merge_stmt_annotations annotations order_annotations
  | Select select ->
    let (schema, params, kind, annotations) = eval_select_full { empty_env with relation_binding } select in
    List.map drop_sources schema, params, kind, annotations
  | CreateRoutine (name,_,_) ->
    [], [], CreateRoutine name, no_stmt_annotations
  | CreateType (name, TypeEnum ctors) ->
     (* TODO the name is lost here, so PostgreSQL enums stop being nominal. See order_kind. *)
     User_types.add name (Type.make_enum_kind ctors);
     [], [], CreateType name, no_stmt_annotations
  | DropType (name, if_exists) ->
     User_types.drop ~if_exists name;
     [], [], DropType name, no_stmt_annotations
  | CreateExtension _ | DropExtension _
  | CreateDatabase _ | DropDatabase _ | AlterDatabase _ | Truncate _ | RecoverTable _
  | CreateSequence _ | AlterSequence _ | DropSequence _ ->
     [], [], Other, no_stmt_annotations

type var_shape =
  | Shape_param
  | Shape_in_param
  | Shape_tuple of string option
  | Shape_choice_in of { param : string option; kind : in_or_not_in; vars : var_shape list }
  | Shape_opt_choice of string option * var_shape list
  | Shape_shared_group of string * var_shape list
  | Shape_choice of string option * ctor_shape list
  | Shape_dyn_select of string option * ctor_shape list
  | Shape_dyn_join of string option
and ctor_shape =
  | Shape_simple of string option * var_shape list
  | Shape_verbatim of string

let rec var_shape = function
  | Single _ -> Shape_param
  | SingleIn _ -> Shape_in_param
  | TupleList (id, _) -> Shape_tuple id.value
  | ChoiceIn { param; kind; vars } -> Shape_choice_in { param = param.value; kind; vars = List.map var_shape vars }
  | OptionActionChoice (id, vars, _, _) -> Shape_opt_choice (id.value, List.map var_shape vars)
  | SharedVarsGroup (vars, id) -> Shape_shared_group (id.value, List.map var_shape vars)
  | Choice (id, cs) -> Shape_choice (id.value, List.map ctor_shape cs)
  | DynamicSelect (id, cs) -> Shape_dyn_select (id.value, List.map ctor_shape cs)
  | DynamicSelectJoin { pid; _ } -> Shape_dyn_join pid.value
  | SourceParameter name -> failed ~at:name.pos "a source parameter cannot be inside a choice"
and ctor_shape = function
  | Simple { ctor = p; body = args; _ } -> Shape_simple (p.value, List.map var_shape (Stdlib.Option.value ~default:[] args))
  | Verbatim (n, _) -> Shape_verbatim n

module Var_unifier : sig
  type t
  val create : Source_parameter.binding -> t
  val note : t -> string -> Type.t -> unit
  val alias : t -> string -> string -> unit
  val typ : t -> string -> default:Type.t -> Type.t
end = struct
  type node = { name : string; mutable state : state }
  and state = Root of Type.t option | Link of node

  type t = { nodes : (string, node) Hashtbl.t; relation_binding : Source_parameter.binding }

  let create relation_binding = { nodes = Hashtbl.create 10; relation_binding }

  let node t name =
    match Hashtbl.find_opt t.nodes name with
    | Some n -> n
    | None -> let n = { name; state = Root None } in Hashtbl.add t.nodes name n; n

  (* one node per variable, so nodes are compared physically *)
  let rec root n =
    match n.state with
    | Root typ -> n, typ
    | Link p -> let (r, _) as res = root p in (* relink directly to root so next lookups are one step *) if r != p then n.state <- Link r; res

  let unify t name t1 t2 =
    let as_column = Source_parameter.unified t.relation_binding Comparable [ t1; t2 ] in
    match Type.common_type (as_column t1) (as_column t2) with
    | Some x ->
      if !Config.debug then eprintfn "unify var %s %s %s => %s" name (Type.show t1) (Type.show t2) (Type.show x);
      x
    | None -> fail "incompatible types for parameter %S : %s and %s" name (Type.show t1) (Type.show t2)

  let note t name typ =
    let (r, existing) = root (node t name) in
    r.state <- Root (Some (Option.map_default (unify t name typ) typ existing))

  let alias t n1 n2 =
    let (r1, _) = root (node t n1) in
    let (r2, t2) = root (node t n2) in
    if r1 != r2 then begin (* physically same root = already aliased *)
      Option.may (note t r1.name) t2;
      r2.state <- Link r1
    end

  let typ t name ~default =
    Stdlib.Option.bind (Hashtbl.find_opt t.nodes name) (snd $ root)
    |> Option.default default
end

(* FIXME unify each choice separately *)
let unify_params ~relation_binding l =
  if !Config.debug then l |> List.iter (fun p -> eprintfn "var %s" (show_var p));
  let unifier = Var_unifier.create relation_binding in
  let choices = Hashtbl.create 10 in
  let source_parameters = List.map (fun (source_parameter : string located) -> source_parameter.value) (source_parameter_occurrences l) in
  let check_source_parameter_conflict role (id : param_id) =
    match id.value with
    | Some name when List.mem name source_parameters ->
      let role = match role with `Value -> "value" | `Choice -> "choice" in
      failed ~at:id.pos "parameter %s is used both as a source parameter and as a %s" name role
    | Some _ | None -> ()
  in
  let rec bound_names vars =
    vars |> List.concat_map (function
      | Single (p, _) | SingleIn (p, _) -> [p.id.value]
      | v -> bound_names (sub_vars v))
  in
  let register p signature =
    match p.value with
    | None -> () (* anonymous ie non-shared *)
    | Some n ->
    match Hashtbl.find_opt choices n, signature with
    | None, _ -> Hashtbl.add choices n signature
    | Some (`Branches (s1, names1)), `Branches (s2, names2) when s1 = s2 ->
      List.iter2 (fun n1 n2 -> match n1, n2 with Some n1, Some n2 -> Var_unifier.alias unifier n1 n2 | _ -> ()) names1 names2
    | Some (`Branches _), `Branches _ -> failed ~at:p.pos "choice %s is used several times with different branches" n
    | Some `Dynamic, `Dynamic -> failed ~at:p.pos "dynamic select %s occurs several times in one statement (not supported)" n
    | Some `Dynamic, `Branches _ | Some (`Branches _), `Dynamic ->
      if n = dynamic_col_param_name then
        failed ~at:p.pos "dynamic_select reserves the name %s for the column picker, rename choice %s" n n
      else
        failed ~at:p.pos "parameter %s is ambiguous : used as both choice and dynamic select" n
  in
  let rec collect var =
    begin match var with
    | Single ({ id; typ; _ }, _) | SingleIn ({ id; typ; _ }, _) ->
      check_source_parameter_conflict `Value id;
      Option.may (fun name -> Var_unifier.note unifier name typ) id.value
    | TupleList (id, _) -> check_source_parameter_conflict `Value id
    | Choice (p, ctors) ->
      check_source_parameter_conflict `Choice p;
      register p (`Branches (List.map ctor_shape ctors, bound_names (List.concat_map ctor_vars ctors)))
    | DynamicSelect (p, _) ->
      check_source_parameter_conflict `Choice p;
      reject_source_parameters "a source parameter cannot be inside a choice" (sub_vars var);
      register p `Dynamic
    | OptionActionChoice _ ->
      reject_source_parameters "a source parameter cannot be inside an optional part of the statement" (sub_vars var)
    | ChoiceIn _ | SharedVarsGroup _ | DynamicSelectJoin _ | SourceParameter _ -> ()
    end;
    List.iter collect (sub_vars var)
  in
  (* if no other clues - input parameters are strict *)
  let final { id; typ; _ } =
    let typ = Option.map_default (Var_unifier.typ unifier ~default:typ) typ id.value in
    make_param ~id ~typ:(Type.undepend typ Strict)
  in
  let rec rewrite = function
    | Single (p, m) -> Single (final p, m)
    | SingleIn (p, m) -> SingleIn (final p, m)
    | v -> map_sub_vars (List.map rewrite) v
  in
  List.iter collect l;
  List.map rewrite l

let is_alpha = function
| 'a'..'z' -> true
| 'A'..'Z' -> true
| _ -> false

let common_prefix = function
| [] -> 0
| x::_ as l ->
  let rec loop i =
    if String.length x <= i then i
    else
      if List.for_all (fun s -> i < String.length s && s.[i] = x.[i]) l then
        loop (i+1)
      else
        i
  in
  let i = loop 0 in
  (* do not allow empty names or starting not with alpha *)
  if List.exists (fun s -> i = String.length s || not (is_alpha s.[i])) l then 0 else i

(* fill inferred sql for VALUES or SET *)
let complete_sql kind sql =
  match kind with
  | Stmt.Insert (Some (kind,schema), _) ->
    let (pre,each,post) = match kind with
    | Values -> "(", (fun _ -> ""), ")"
    | Assign -> "", (fun name -> name ^" = "), ""
    in
    let module B = Buffer in
    let b = B.create 100 in
    B.add_string b sql;
    B.add_string b " ";
    B.add_string b pre;
    let params = ref [] in
    let first = common_prefix @@ List.map (fun attr -> attr.Sql.name) schema in
    schema |> List.iter (fun attr ->
      if !params <> [] then B.add_string b ",";
      let attr_ref_prefix = each attr.Sql.name in
      let attr_name = String.slice ~first attr.Sql.name in
      let attr_ref = "@" ^ attr_name in
      let pos_start = B.length b + String.length attr_ref_prefix in
      let pos_end = pos_start + String.length attr_ref in
      (* autoincrement is special - nullable on insert, strict otherwise *)
      let typ = if Constraints.mem Autoincrement attr.extra then Type.nullable attr.domain.t else attr.domain in
      let param = Single (make_param ~id:{value=Some attr_name; pos=(pos_start,pos_end)} ~typ, Meta.empty()) in
      B.add_string b attr_ref_prefix;
      B.add_string b attr_ref;
      tuck params param;
    );
    B.add_string b post;
    (B.contents b, List.rev !params)
  | _ -> (sql,[])

type signature = {
  sql : string;
  schema : schema_column list;
  vars : var list;
  kind : Stmt.kind;
}
[@@deriving show, eq, json, jsonschema]

type result = {
  typed : signature;
  dialect_features : Dialect.dialect_support list;
  annotations : stmt_annotations;
  source_parameters : Source_parameter.t list;
}

let scope_of ?cte from =
  let (ctes, _, cte_annotations) =
    Stdlib.Option.fold ~none:([], [], no_stmt_annotations) ~some:(eval_cte ~relation_binding:(Open ignore)) cte in
  let (_, _, _, from_annotations) =
    eval_nested { empty_env with ctes; scope = Subquery; relation_binding = Open ignore } from
  in
  merge_stmt_annotations cte_annotations from_annotations

let eval_parsed sql { Parser.stmt; dialect_features } =
  let demands = ref [] in
  let relation_binding = Source_parameter.Open (tuck demands) in
  let schema, vars, kind, annotations = eval ~relation_binding stmt in
  let sql, implicit_vars = complete_sql kind sql in
  let vars = unify_params ~relation_binding (vars @ implicit_vars) in
  let typed = { sql; schema; vars; kind } in
  let evaluate select =
    let relation_binding = Source_parameter.Open ignore in
    try
      let columns, vars, _, _ = eval_select_full { empty_env with scope = Subquery; relation_binding } select in
      let columns = Schema.Source.to_schema (attrs_only "Reusable relation must have fixed columns" columns) in
      Ok (columns, unify_params ~relation_binding vars)
    with exn when Parser_utils.is_reportable_sql_error exn -> Error exn
  in
  match Source_parameter_resolver.run ~evaluate ~schema ~vars ~demands:(List.rev !demands) with
  | None -> { typed; dialect_features; annotations; source_parameters = [] }
  | Some resolved ->
    let fill_columns = function
      | Pending_source_parameter { alias; name } -> Table_columns (alias, Source_parameter_resolver.offered_columns resolved name)
      | Table_columns _ as table -> table
    in
    { typed = { typed with schema = resolved.schema; vars = resolved.vars };
      dialect_features;
      source_parameters = resolved.source_parameters;
      annotations =
        { annotations with
          expr_types =
            List.map (fun (typed : Type.t located) ->
              { typed with value = Source_parameter_resolver.first_instance resolved typed.value })
              annotations.expr_types;
          result_aliases =
            List.map (fun (aliased : attr located) ->
              let domain = Source_parameter_resolver.first_instance resolved aliased.value.domain in
              { aliased with value = { aliased.value with domain } })
              annotations.result_aliases;
          src_tbls = List.map fill_columns annotations.src_tbls;
          select_scopes =
            List.map (fun (scope : select_scope) -> { scope with src_tbls = List.map fill_columns scope.src_tbls })
              annotations.select_scopes } }

let parse sql = eval_parsed sql (Parser.parse_stmt sql)
