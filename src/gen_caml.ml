(* OCaml code generation *)

open Printf
open ExtLib
open Sqlgg
open Prelude

open Gen
open Sql

module Name = struct

(* http://caml.inria.fr/pub/docs/manual-ocaml-4.07/manual049.html *)
let reserved = [
"and";
"as";
"asr";
"assert";
"begin";
"class";
"constraint";
"do";
"done";
"downto";
"else";
"end";
"exception";
"external";
"false";
"for";
"fun";
"function";
"functor";
"if";
"in";
"include";
"inherit";
"initializer";
"land";
"lazy";
"let";
"lor";
"lsl";
"lsr";
"lxor";
"match";
"method";
"mod";
"module";
"mutable";
"new";
"nonrec";
"object";
"of";
"open!";
"open";
"or";
"private";
"rec";
"sig";
"struct";
"then";
"to";
"true";
"try";
"type";
"val";
"virtual";
"when";
"while";
"with";
]

let ident ~prefix name =
  assert (prefix <> "");
  match name with
  | "" -> prefix
  | _ ->
  if List.mem name reserved then
    name ^ "_"
  else
    let name = String.map (function ('a'..'z' | 'A'..'Z' | '0'..'9' as c) -> c | _ -> '_') name in
    match name.[0] with
    | '0'..'9' | '_' -> prefix ^ name
    | _ -> String.uncapitalize_ascii name

let idents ~prefix l =
  let rec choose acc base n =
    let name = sprintf "%s%d" base n in
    if List.mem name acc then choose acc base (n+1) else name
  in
  List.fold_left (fun acc x ->
    let x = ident ~prefix x in
    (if List.mem x acc then choose acc x 0 else x) :: acc) [] l
  |> List.rev

end

let inline_values = String.concat " "

let idents_of_attrs ~prefix attrs =
  Name.idents ~prefix (List.map (fun a -> a.Sql.name) attrs)

let quote = String.replace_chars (function '\n' -> "\\n\\\n" | '\r' -> "" | '"' -> "\\\"" | c -> String.make 1 c)
let quote s = "\"" ^ quote s ^ "\""

let rec replace_all ~str ~sub ~by =
  match String.replace ~str ~sub ~by with
  | (true,s) -> replace_all ~str:s ~sub ~by
  | (false,s) -> s

let quote_comment_inline str =
  List.fold_left (fun str (sub, by) -> replace_all ~str ~sub ~by) str ["*)", "* )"; "(*", "( *"]

let make_comment str = "(* " ^ (quote_comment_inline str) ^ " *)"
let comment () fmt = Printf.ksprintf (indent_endline $ make_comment) fmt

let empty_line () = emit "\n"

let enum_ids : (string list, int) Hashtbl.t = Hashtbl.create 100

let enum_name = Printf.sprintf "Enum_%d"

let get_enum_name ctors = enum_name (Hashtbl.find enum_ids (Type.Enum_kind.Ctors.elements ctors))

let field_name_of_param_id (p : Sql.param_id) =
  match p.value with Some s -> String.capitalize_ascii s | None -> failwith "dynamic select branch must have a label"

let scoped_field_name name =
  let name = String.lowercase_ascii name in
  if List.mem name Name.reserved then name ^ "_" else name

type dynamic_info = {
  param_id: Sql.param_id;
  module_name: string;
  param_name: string;
  ctors: Sql.ctor list;
  schema_fields: Sql.attr Sql.dynamic_field list;
}

type scoped_field = {
  field_name: string;
  field_args: Sql.var list;
  field_schema: Sql.attr Sql.dynamic_field;
  field_ctor: Sql.ctor;
}

module L = struct
  open Type

  let as_lang_type = function
  | { t = Blob; nullability } -> type_name { t = Text; nullability }
  | { t = StringLiteral _; nullability } -> type_name { t = Text; nullability }
  | { t = FloatingLiteral _; nullability } -> type_name { t = Float; nullability }
  | { t = Decimal _; nullability; } -> type_name { t = Decimal { precision = None; scale = None }; nullability } 
  | { t = Int; _ }
  | { t = Text; _ }
  | { t = Float; _ }
  | { t = Bool; _ }
  | { t = Datetime; _ }
  | { t = Union _; _ }
  | { t = Json; _ }
  | { t = Json_path; _ }
  | { t = One_or_all; _ }
  | { t = UInt64; _ }
  | { t = Any; _ } as t -> type_name t
  | { t = Row_field column; _ } -> uninstantiated_row_field column

  let as_runtime_repr_name = function
  | { t = Blob; _ }
  | { t = Text; _ }
  | { t = Any; _ }
  | { t = Union _; _ }
  | { t = Json_path; _ }
  | { t = StringLiteral _; _ } -> "string"
  | { t = Int; _ } -> "int64"
  | { t = Float; _ }
  | { t = FloatingLiteral _; _ } -> "float"
  | { t = Bool; _ } -> "bool"
  | { t = Datetime; _ }
  | { t = Decimal _; _ } -> "float"
  | { t = Json; _ } -> "json"
  | { t = UInt64; _ } -> "uint64"
  | { t = One_or_all; _ } -> "text"
  | { t = Row_field column; _ } -> uninstantiated_row_field column


  let as_api_type = as_lang_type
end

let codec_get_column, codec_set_param =
  let codec name meta =
    match Sql.Meta.find_opt meta "module", Sql.Meta.find_opt meta name with
    | Some m, fn -> Some (sprintf "%s.%s" m (Option.default name fn))
    | None, fn -> fn
  in
  codec "get_column", codec "set_param"

let with_codec_src src ~offset codec f =
  match codec with
  | Some (_ : string) -> with_src src ~offset f
  | None -> f ()

type codec_impl =
  | Custom_codec of string
  | Enum_codec of string
  | Builtin_codec of Type.t
let resolve_codec find typ meta =
  match find meta with
  | Some f -> Custom_codec f
  | None ->
    match typ.Type.t with
    | Union { ctors; _ } -> Enum_codec (get_enum_name ctors)
    | _ -> Builtin_codec typ

let format_get_column ~row ~idx attr =
  let null_suffix = if is_attr_nullable attr then "_nullable" else "" in
  let format_t_get_column type_name =
    sprintf "T.get_column_%s%s %s %s" type_name null_suffix row idx
  in
  match resolve_codec codec_get_column attr.domain attr.meta with
  | Custom_codec getter ->
    sprintf "%s%s (%s)" getter null_suffix (format_t_get_column (L.as_runtime_repr_name attr.domain))
  | Enum_codec m ->
    sprintf "%s.get_column%s %s %s" m null_suffix row idx
  | Builtin_codec t ->
    format_t_get_column (L.as_lang_type t)

let relation_chosen name = sprintf "__sqlgg_source_parameter_%s" name
let relation_module name = sprintf "Sqlgg_source_parameter_%s" name

let relation_field name field = sprintf "%s.%s.%s" (relation_chosen name) (relation_module name) field

let relation_provided (stmt : Query.t) index field =
  List.find_map (fun (source_parameter : Source_parameter.t) ->
    if List.exists (Source_parameter.equal_index index) (Source_parameter.indices source_parameter)
    then Some (relation_field source_parameter.name field)
    else None)
    stmt.source_parameters

let get_column (stmt : Query.t) index attr =
  match relation_provided stmt (Column index) (sprintf "get_%d" index) with
  | Some getter -> sprintf "(%s stmt %d)" getter index
  | None -> sprintf "(%s)" (format_get_column ~row:"stmt" ~idx:(string_of_int index) attr)

module T = Translate(L)

let schema_to_columns schema =
  List.filter_map (function
    | Sql.Attr col -> Some col
    | Dynamic _ -> None
  ) schema

let format_labeled_param name value = sprintf "~%s:%s" name value

let emit_row_binder name emit_body =
  output "let %s stmt =" name;
  indented emit_body;
  output "in";
  name

let output_schema_binder_labeled (stmt : Query.t) =
  let cols = schema_to_columns stmt.schema in
  let args = idents_of_attrs ~prefix:"r" (List.map (fun { value; _ } -> value) cols) in
  emit_row_binder "invoke_callback" (fun () ->
    output "callback";
    indented (fun () ->
      List.iteri (fun index (arg, { value = attr; pos }) ->
        with_codec_src stmt.src ~offset:(fst pos) (codec_get_column attr.meta) (fun () ->
          output "%s" (format_labeled_param arg (get_column stmt index attr))))
        (List.combine args cols)))

let output_select1_cb (stmt : Query.t) =
  let cols = schema_to_columns stmt.schema in
  emit_row_binder "get_row" (fun () ->
    match !line_directives with
    | Some _ when List.exists (fun { value; _ } -> Option.is_some (codec_get_column value.meta)) cols ->
      let last = List.length cols - 1 in
      List.iteri (fun index { value = attr; pos } ->
        with_codec_src stmt.src ~offset:(fst pos) (codec_get_column attr.meta) (fun () ->
          output "%s%s" (get_column stmt index attr) (if index < last then "," else "")))
        cols
    | Some _ | None ->
      cols |> List.mapi (fun index { value; _ } -> get_column stmt index value) |> String.concat ", " |> indent_endline)

let select_func_of_kind = function
| Stmt.Select `Zero_one -> "select_one_maybe"
| Stmt.Select `One -> "select_one"
| _ -> "select"

let query_expr ~sql ({ name; stmt; _ } : Query.named) =
  let table t = quote (Sql.show_table_name t) in
  let tables ts = sprintf "[%s]" (String.concat "; " (List.map table ts)) in
  let k fmt = ksprintf (fun s -> sprintf "Sqlgg_traits.Query.(%s)" s) fmt in
  let kind =
    match stmt.kind with
    | Stmt.Select `Zero_one -> k "Select Zero_one"
    | Stmt.Select `One -> k "Select One"
    | Stmt.Select `Nat -> k "Select Nat"
    | Stmt.Insert (_, t) -> k "Insert %s" (table t)
    | Stmt.Create t -> k "Create %s" (table t)
    | Stmt.CreateIndex s -> k "CreateIndex %s" (quote s)
    | Stmt.Update (Some t) -> k "Update (Some %s)" (table t)
    | Stmt.Update None -> k "Update None"
    | Stmt.Delete ts -> k "Delete %s" (tables ts)
    | Stmt.Alter ts -> k "Alter %s" (tables ts)
    | Stmt.Drop t -> k "Drop %s" (table t)
    | Stmt.CreateRoutine t -> k "CreateRoutine %s" (table t)
    | Stmt.CreateType s -> k "CreateType %s" (quote s)
    | Stmt.DropType s -> k "DropType %s" (quote s)
    | Stmt.Other -> "Sqlgg_traits.Query.Other"
  in
  let filename =
    List.find_map (function Props.File file -> Some file | _ -> None) stmt.props
    |> Stdlib.Option.fold ~none:"" ~some:(fun file -> sprintf "~filename:%s " (quote file))
  in
  sprintf "(Sqlgg_traits.Query.make %s~sql:%s ~name:%s ~kind:%s ())"
    filename sql (quote (String.uncapitalize_ascii name)) kind

let is_single_row_select (stmt : Query.t) =
  match stmt.kind, stmt.schema with
  | Stmt.Select (`One | `Zero_one), _ :: _ -> true
  | _ -> false

let has_row_callback (stmt : Query.t) =
  match stmt.schema, stmt.kind with
  | [], _ -> false
  | _, Stmt.Select (`Zero_one | `One) -> false
  | _ -> true

let module_kind_name = function
  | `Direct -> "Direct"
  | `Single -> "Single"
  | `Fold -> "Fold"
  | `List -> "List"

let supports_module_kind module_kind stmt =
  match module_kind with
  | `List | `Fold -> has_row_callback stmt
  | `Single -> is_single_row_select stmt
  | `Direct -> true

let emit_module_gen ~footer name body =
  output "module %s = struct" name;
  indented body;
  output "%s" (footer name)

let emit_module = emit_module_gen ~footer:(fun _ -> "end")
let emit_module_annotated = emit_module_gen ~footer:(sprintf "end (* module %s *)")

let emit_module_kind_variants stmt emit =
  [`Fold; `List] |> List.iter (fun module_kind ->
    if supports_module_kind module_kind stmt then begin
      emit_module_annotated (module_kind_name module_kind) (fun () -> emit module_kind);
      empty_line ()
    end)

let emit_cols_module ~brand_decl ~field_names body =
  List.iter (fun line -> output "%s" line) brand_decl;
  output "include Sqlgg_scope.Make (struct type nonrec brand = brand type row = T.row type params = T.params end)";
  emit_module "Cols" body;
  output "include Cols";
  output "let cols = object";
  indented (fun () ->
    List.iter (fun name -> output "method %s = Cols.%s" name name) field_names);
  output "end"

type consumer = {
  c_init : unit -> unit;
  c_bind : string * string;
  c_callback : direct:string -> fold:string -> list:string -> string;
  c_finish : unit -> unit;
}

let consumer = function
  | `Direct | `Single ->
    { c_init = (fun () -> ());
      c_bind = ("", "");
      c_callback = (fun ~direct ~fold:_ ~list:_ -> direct);
      c_finish = (fun () -> ()) }
  | `Fold ->
    { c_init = (fun () -> output "let r_acc = ref acc in");
      c_bind = ("IO.(>>=) (", ")");
      c_callback = (fun ~direct:_ ~fold ~list:_ -> fold);
      c_finish = (fun () -> output "(fun () -> IO.return !r_acc)") }
  | `List ->
    { c_init = (fun () -> output "let r_acc = ref [] in");
      c_bind = ("IO.(>>=) (", ")");
      c_callback = (fun ~direct:_ ~fold:_ ~list -> list);
      c_finish = (fun () -> output "(fun () -> IO.return (List.rev !r_acc))") }

let relation_labels ?(taken = []) names =
  List.drop (List.length taken) (Name.idents ~prefix:"arg" (taken @ List.map String.uncapitalize_ascii names))

let apply_type name = function
  | [] -> name
  | [ x ] -> x ^ " " ^ name
  | l -> "(" ^ String.concat ", " l ^ ") " ^ name

let emit_func ~name ~has_callback ~annotated_inputs ~module_kind (stmt : Query.t) body =
  let c = consumer module_kind in
  let format_input v =
    match List.find_opt (fun (name, _) -> String.equal name v) annotated_inputs with
    | Some (_, input) -> input
    | None -> "~" ^ v
  in
  let inputs =
    inline_values (List.map (fun v -> "~" ^ v) (Props.substs stmt.props) @ List.map format_input (names_of_vars stmt.vars))
    ^ (if has_callback then " callback" else "")
    ^ (if module_kind = `Fold then " acc" else "")
  in
  output "let %s db %s =" name inputs;
  indented (fun () ->
    body c;
    c.c_finish ());
  empty_line ()

let make_variant_name i name ~is_poly =
  let prefix = if is_poly then "`" else "" in 
  prefix ^ match name with
  | None -> sprintf "V_%d" i
  | Some n -> String.capitalize_ascii n

let vname n = make_variant_name 0 (Some n)
  
let rec flatten_shared_vars vars =
  List.concat_map (function
    | Sql.SharedVarsGroup (vars, _) -> flatten_shared_vars vars
    | var -> [var]
  ) vars

let match_variant_pattern i name args ~is_poly =
  let variant_name = make_variant_name i name ~is_poly in
  match args with
  | None | Some [] -> variant_name
  | Some arg_list ->
    let arg_list = flatten_shared_vars arg_list in
    let (_, _, all_wildcard), patterns =
      List.fold_left_map (fun (seen_wildcards, seen_names, all_wc) arg ->
        let make_wildcard_param value = 
          if List.mem value seen_wildcards
            then ((seen_wildcards, seen_names, all_wc), None)
            else ((value :: seen_wildcards, seen_names, all_wc), Some "_") in
        match arg with
        | Sql.Single (param, _) | SingleIn (param, _) -> make_wildcard_param param.id.value
        | SharedVarsGroup _
        | Choice ({ value = None; _ }, _)
        | TupleList ({ value = None; _ }, _) 
        | OptionActionChoice ({ value = None; _ }, _, _, _)
        | ChoiceIn { param = { value = None; _ }; _ }
        | DynamicSelect ({ value = None; _ }, _) ->
          ((seen_wildcards, seen_names, all_wc), Some "_")
        | TupleList ({ value = Some s; _ }, _) 
        | Choice ({ value = Some s; _ }, _)
        | DynamicSelect ({ value = Some s; _ }, _)
        | OptionActionChoice ({ value = Some s; _ }, _, _, _)
        | ChoiceIn { param = { value = Some s; _ }; _ } ->
            if List.mem s seen_names
            then ((seen_wildcards, seen_names, false), None)
            else ((seen_wildcards, s :: seen_names, false), Some s)
        | DynamicSelectJoin _ | SourceParameter _ ->
          ((seen_wildcards, seen_names, all_wc), None)
      ) ([], [], true) arg_list
    in
    let patterns = List.filter_map identity patterns in
    if patterns = [] then
      variant_name
    else if all_wildcard then
      variant_name ^ " _"
    else
      variant_name ^ " (" ^ String.concat ", " patterns ^ ")"

let set_param_nullable ~null ~scrutinee ~bound ~body =
  output "begin match %s with None -> %s | Some %s -> %s end;" scrutinee null bound body

let emit_param_value ~meta typ pname =
  let nullable = Type.is_nullable typ in
  let set_param_nullable ~bound ~body =
    set_param_nullable ~null:"T.set_param_null p" ~scrutinee:pname ~bound ~body
  in
  match resolve_codec codec_set_param typ meta with
  | Custom_codec setter ->
      let set = sprintf "T.set_param_%s p (%s %s);" (L.as_runtime_repr_name typ) setter pname in
      if nullable then set_param_nullable ~bound:pname ~body:set else output "%s" set
  | Enum_codec m ->
      if nullable then set_param_nullable ~bound:"v" ~body:(m ^ ".set_param p v")
      else output "%s.set_param p %s;" m pname
  | Builtin_codec t ->
      let ptype = L.as_api_type t in
      if nullable then set_param_nullable ~bound:"v" ~body:(sprintf "T.set_param_%s p v" ptype)
      else output "T.set_param_%s p %s;" ptype pname

let var_offset ~reference var = Option.default (Sql.var_pos var) reference

type var_class =
  | Bound_param of Sql.Type.t Sql.param * Sql.Meta.t
  | Substituted
  | No_params
  | Where_in_group of Sql.param_id * Sql.var list
  | Option_group of Sql.param_id * Sql.var list
  | Choice_group of Sql.param_id * Sql.ctor list
  | Shared_group of Sql.var list
  | Relation_params of string

let classify_var = function
  | Single (p, meta) -> Bound_param (p, meta)
  | TupleList (p, Where_in _) -> Where_in_group (p, [])
  | TupleList _ -> Substituted
  | SingleIn _ | DynamicSelect _ | DynamicSelectJoin _ -> No_params
  | SourceParameter name -> Relation_params name.value
  | ChoiceIn { param; vars; _ } -> Where_in_group (param, vars)
  | OptionActionChoice (id, vars, _, _) -> Option_group (id, vars)
  | Choice (id, ctors) -> Choice_group (id, ctors)
  | SharedVarsGroup (vars, _) -> Shared_group vars

let rec has_set_params vars =
  List.exists (fun var ->
    match classify_var var with
    | Bound_param _ | Relation_params _ -> true
    | Substituted | No_params -> false
    | Where_in_group (_, vars) | Option_group (_, vars) | Shared_group vars -> has_set_params vars
    | Choice_group (_, ctors) -> has_set_params (List.concat_map Sql.ctor_vars ctors)
  ) vars

let set_var ?leaf (stmt : Query.t) index var =
  let execute_generators = List.iter (fun f -> f ()) in
  let with_indent action = inc_indent (); action (); dec_indent () in
  let unless_empty gens use = if gens = [] then None else Some (fun () -> use gens) in
  let pattern_param_id = function
    | Single ({ id; _ }, _) | SingleIn ({ id; _ }, _) | TupleList (id, _)
    | ChoiceIn { param = id; _ } | OptionActionChoice (id, _, _, _)
    | Choice (id, _) | DynamicSelect (id, _) -> Some id
    | DynamicSelectJoin _ | SharedVarsGroup _ | SourceParameter _ -> None
  in
  let option_payload_names vars =
    let (_, payload_names) =
      List.fold_left (fun (seen, acc) var ->
        let bind_name = match var with
          | Single ({ id; _ }, _) | SingleIn ({ id; _ }, _) | TupleList (id, _) -> id.value
          | _ -> None
        in
        match bind_name with
        | Some name when List.mem name seen -> (seen, acc)
        | _ ->
          let seen = Option.map_default (fun name -> name :: seen) seen bind_name in
          let name = Stdlib.Option.value ~default:"_" (Stdlib.List.nth_opt (names_of_vars [var]) 0) in
          (seen, name :: acc)
      ) ([], []) vars
    in
    List.rev payload_names
  in

  let rec filter_generators ~reference index vars = List.filter_map (aux ~reference index) vars

  and set_param_patterns ~reference index vars payload_names =
    let bound_names =
      List.filter_map (fun var ->
        match aux ~reference index var, pattern_param_id var with
        | Some _, Some id -> Some (make_param_name index id)
        | Some _, None -> Stdlib.List.nth_opt (names_of_vars [var]) 0
        | None, _ -> None
      ) vars
    in
    List.map (fun name ->
      if List.mem name bound_names then name else "_"
    ) payload_names

  and aux ~reference index var =
    let offset = var_offset ~reference var in
    match classify_var var with
    | Bound_param (p, meta) ->
      Some (fun () -> with_codec_src stmt.src ~offset (codec_set_param meta) (fun () ->
        match leaf with
        | Some bind -> bind ~meta index p
        | None ->
          let value = show_param_name p index in
          match Stdlib.Option.bind p.id.value (fun name -> relation_provided stmt (Parameter name) ("bind_" ^ name)) with
          | Some bind -> output "%s p %s;" bind value
          | None -> emit_param_value ~meta p.typ value))
    | Relation_params name ->
      Some (fun () -> output "%s p;" (relation_field name "set"))
    | Substituted | No_params ->
      None
    | Shared_group vars ->
      unless_empty (filter_generators ~reference:(Some offset) index vars) execute_generators
    | Where_in_group (param, vars) ->
      unless_empty (filter_generators ~reference index vars) (fun generators ->
        output "begin match %s with" (make_param_name index param);
        output "| [] -> ()";
        output "| _ :: _ ->";
        with_indent (fun () ->
          execute_generators generators;
          output "()"
        );
        output "end;")
    | Option_group (name, vars) ->
      unless_empty (filter_generators ~reference index vars) (fun generators ->
        let patterns = set_param_patterns ~reference index vars (option_payload_names vars) in
        let param_pattern = match patterns with
          | [single] -> single
          | many -> "(" ^ String.concat ", " many ^ ")"
        in
        output "begin match %s with" (make_param_name index name);
        output "| None -> ()";
        output "| Some %s ->" param_pattern;
        with_indent (fun () -> execute_generators generators);
        output "end;")
    | Choice_group (name, ctors) ->
      let branch i = function
        | Verbatim (n, _) ->
          `Unit (fun () -> output "| %s -> ()" (vname n ~is_poly:true))
        | Simple { ctor = param; body = args; _ } ->
          let inner = filter_generators ~reference index (Stdlib.Option.value ~default:[] args) in
          let variant_name = make_variant_name i param.value ~is_poly:true in
          let pattern_args =
            match args, inner with
            | (Some [] | None), [] -> ""
            | (Some [] | None), _ -> (match param.value with Some n -> " " ^ n | None -> "")
            | Some _, [] -> " _"
            | Some vars, _ ->
              let vars = flatten_shared_vars vars in
              " (" ^ String.concat "," (set_param_patterns ~reference index vars (names_of_vars vars)) ^ ")"
          in
          (match inner with
          | [] -> `Unit (fun () -> output "| %s%s -> ()" variant_name pattern_args)
          | inner -> `Gen (fun () ->
              output "| %s%s ->" variant_name pattern_args;
              with_indent (fun () -> execute_generators inner)))
      in
      let branches = List.mapi branch ctors in
      let units = List.filter_map (function `Unit f -> Some f | `Gen _ -> None) branches in
      let gens = List.filter_map (function `Gen f -> Some f | `Unit _ -> None) branches in
      unless_empty gens (fun gens ->
        output "begin match %s with" (make_param_name index name);
        execute_generators (units @ gens);
        output "end;")
  in
  Option.may (fun g -> g ()) (aux ~reference:None index var)

let rec eval_count_params vars =
  let (static, choices, bool_choices, choices_in, relations) =
    let rec group_vars (static, choices, bool_choices, choices_in, relations) = function
      | [] -> (List.rev static, List.rev choices, List.rev bool_choices, List.rev choices_in, List.rev relations)
      | x::xs ->
        match classify_var x with
        | Bound_param _ | Substituted -> group_vars (true::static, choices, bool_choices, choices_in, relations) xs
        | No_params -> group_vars (false::static, choices, bool_choices, choices_in, relations) xs
        | Option_group (id, vars) -> group_vars (static, choices, (id, vars)::bool_choices, choices_in, relations) xs
        | Where_in_group (id, vars) -> group_vars (static, choices, bool_choices, (id, vars)::choices_in, relations) xs
        | Choice_group (id, ctors) -> group_vars (static, (id, ctors)::choices, bool_choices, choices_in, relations) xs
        | Relation_params name -> group_vars (static, choices, bool_choices, choices_in, name::relations) xs
        | Shared_group vars ->
          let static', choices', bool_choices', choices_in', relations' = group_vars ([], [], [], [], []) vars in
          group_vars (static' @ static, choices' @ choices, bool_choices' @ bool_choices, choices_in' @ choices_in, relations' @ relations) xs
    in
    group_vars ([], [], [], [], []) vars
  in
  (* one shape for every dynamic contribution: " + (match X with P -> n | ...)" *)
  let count_match name arms =
    sprintf " + (match %s with %s)" name
      (arms |> List.map (fun (p, n) -> p ^ " -> " ^ n) |> String.concat " | ")
  in
  let counts fmt groups = groups |> List.mapi fmt |> String.concat "" in
  let static = string_of_int (List.length @@ List.filter (fun x -> x) static) in
  let choices_in = choices_in |> counts (fun i (param, vars) ->
    count_match (make_param_name i param)
      ["[]", "0"; "_ :: _", eval_count_params vars])
  in
  let bool_choices = bool_choices |> counts (fun i (param_id, vars) ->
    count_match (make_param_name i param_id)
      [ match_variant_pattern i (Some "Some") (Some vars) ~is_poly:false, eval_count_params vars;
        match_variant_pattern i (Some "None") None ~is_poly:false, "0" ])
  in
  let choices = choices |> counts (fun i (name, ctors) ->
    count_match (make_param_name i name)
      (ctors |> List.mapi (fun i -> function
        | Verbatim (n, _) -> vname n ~is_poly:true, "0"
        | Simple { ctor = param; body = args; _ } ->
          match_variant_pattern i param.value args ~is_poly:true,
          eval_count_params (Stdlib.Option.value ~default:[] args))))
  in
  let relation_counts = List.map (fun name -> relation_field name "count") relations in
  String.concat " + " ((static ^ choices_in ^ choices ^ bool_choices) :: relation_counts)

let emit_set_params ~count emit_vars =
  output "let set_params stmt =";
  inc_indent ();
  output "let p = T.start_params stmt (%s) in" count;
  emit_vars ();
  output "T.finish_params p";
  dec_indent ();
  output "in";
  "set_params"

let rec exclude_in_vars l =
  List.filter_map
    (function
      | SingleIn _ -> None
      | TupleList (_, Where_in _) as v -> Some v
      | TupleList _ -> None
      | v -> Some (Sql.map_sub_vars exclude_in_vars v))
    l

let output_params_binder (stmt : Query.t) =
  match exclude_in_vars stmt.vars with
  | [] -> "T.no_params"
  | vars -> emit_set_params ~count:(eval_count_params vars) (fun () -> List.iteri (set_var stmt) vars)

let rec has_bound_params vars =
  List.exists (function
    | Sql.Single _ -> true
    | v -> has_bound_params (Sql.sub_vars v)) vars

let can_execute_unprepared (stmt : Query.t) =
  match stmt.schema with
  | [] -> not (has_bound_params stmt.vars)
  | _ :: _ -> false


let as_literal_type t = match t.Type.t with Blob -> Sql.Type.type_name t | _ -> L.as_lang_type t

let make_to_literal meta typ =
  match resolve_codec codec_set_param typ meta with
  | Custom_codec setter ->
    let trait_type_name = match typ.Type.t with | Union _ -> "Text" | StringLiteral _ -> "Text" | _ -> as_literal_type typ in
    sprintf "(fun v -> T.Types.%s.%s_to_literal (%s v))" trait_type_name (L.as_runtime_repr_name typ) setter
  | Enum_codec m -> sprintf "%s.to_literal" m
  | Builtin_codec t -> sprintf "T.Types.%s.to_literal" (as_literal_type t)

let output_literal_codecs ~src vars =
  match !line_directives with
  | None -> make_to_literal
  | Some _ ->
    let custom offset =
      List.filter_map (fun (typ, meta) ->
        Option.map (fun _ -> make_to_literal meta typ, offset) (codec_set_param meta))
    in
    let rec codecs ~reference vars =
      List.concat_map
        (fun var ->
          let offset = var_offset ~reference var in
          match var with
          | SingleIn (param, meta) -> custom offset [ param.typ, meta ]
          | TupleList (_, Insertion schema) -> custom offset (List.map (fun attr -> attr.domain, attr.meta) schema)
          | TupleList (_, Where_in { value = (types, _); _ }) -> custom offset types
          | Single _ | TupleList (_, ValueRows _) | DynamicSelectJoin _ | SourceParameter _ -> []
          | SharedVarsGroup (vars, _) -> codecs ~reference:(Some offset) vars
          | ChoiceIn _ | Choice _ | DynamicSelect _ | OptionActionChoice _ -> codecs ~reference (Sql.sub_vars var))
        vars
    in
    let bound =
      codecs ~reference:None vars
      |> unique_by ~key:fst
      |> List.mapi (fun index (codec, offset) ->
        let name = sprintf "__sqlgg_literal_%d" index in
        with_src src ~offset (fun () -> output "let %s = %s in" name codec);
        codec, name)
    in
    fun meta typ ->
      let codec = make_to_literal meta typ in
      Option.default codec (List.assoc_opt codec bound)

let gen_in_substitution ~to_literal meta var =
  if Option.is_none var.id.value then failwith "empty label in IN param";
  sprintf {code| "(" ^ String.concat ", " (List.map %s %s) ^ ")"|code}
    (to_literal meta var.typ)
    (Option.get var.id.value)

let gen_tuple_printer ~to_literal ~is_row _label schema =
  let params = idents_of_attrs ~prefix:"col" schema in
  let open_paren = if is_row then {|then "ROW(" else ", ROW("|} else {|then "(" else ", ("|} in
  sprintf
    {|(fun _sqlgg_idx (%s) -> Buffer.add_string _sqlgg_b (if _sqlgg_idx = 0 %s); %s Buffer.add_char _sqlgg_b ')')|}
    (String.concat ", " params)
    open_paren
    (String.concat " " @@
     List.mapi
     (fun idx (name, attr) ->
        let { domain; meta; _ } = attr in
        (if idx = 0 then "" else {|Buffer.add_string _sqlgg_b ", "; |}) ^
        sprintf {|Buffer.add_string _sqlgg_b (%s);|}
          (let render = sprintf "%s %s" (to_literal meta domain) in
           if is_attr_nullable attr then 
           (sprintf {|match %s with None -> "NULL" | Some v -> %s|} name (render "v") )
           else render name))
     (List.combine params schema))

let resolve_tuple_label id = match id.value with
| None -> failwith "empty label in tuple param"
| Some value -> value

let gen_tuple_substitution ~to_literal ~is_row label schema =
  sprintf
    {|(let _sqlgg_b = Buffer.create 13 in List.iteri %s %s; Buffer.contents _sqlgg_b)|}
    (gen_tuple_printer ~to_literal ~is_row label schema)
    label 

let guard_empty_insertion sql_pieces ~empty body =
  match
    List.find_map
      (function
        | `SubstTuple (id, Insertion _) -> Some (resolve_tuple_label id)
        | `SubstTuple (_, (Where_in _ | ValueRows _))
        | `Text _ | `Choice _ | `Optional _ | `DynamicSelect _ | `DynamicIn _ | `SubstIn _ | `Cond _
        | `Relation _ | `Bind _ -> None)
      sql_pieces
  with
  | None -> body
  | Some rows -> sprintf {|( match %s with [] -> %s | _ :: _ -> %s)|} rows empty body

let make_schema_of_tuple_types label =
  List.mapi (fun idx (domain, meta) -> {
    name=(sprintf "%s_%Ln" label idx); domain; extra = Constraints.empty; meta;
  })   

let join_ctors_of_vars vars =
  let joins = List.filter_map (function
    | Sql.DynamicSelectJoin { pos; source; _ } -> Some (fst pos, source)
    | Sql.Single _ | SingleIn _ | ChoiceIn _ | Choice _ | DynamicSelect _
    | TupleList _ | OptionActionChoice _ | SharedVarsGroup _ | SourceParameter _ -> None) vars
  in
  let occurrences =
    List.fold_left (fun acc (_, s) ->
      String_map.add s.Sql.table.tn (1 + Option.default 0 (String_map.find_opt s.Sql.table.tn acc)) acc)
      String_map.empty joins
  in
  let base (_, source) =
    let tn = source.Sql.table.tn in
    let name = (Sql.join_source_name source).tn in
    if String_map.find tn occurrences > 1 && name <> tn then tn ^ "_" ^ name else tn
  in
  let ctors =
    joins |> List.map base |> Name.idents ~prefix:"join" |> List.map String.capitalize_ascii
  in
  List.map2 (fun (join_id, _) ctor -> join_id, ctor) joins ctors

let join_ctor join_ctors join_id =
  try List.assoc join_id join_ctors with Not_found -> fail "unknown dynamic join %d" join_id

let cond_test ~ctor_of ~deps_of = function
  | Sql_template.Dep_selected (pid, dep_id) -> sprintf "List.mem %s %s" (ctor_of dep_id) (deps_of pid)

let render_cond ~ctor_of ~deps_of ~empty cond body =
  sprintf "(if %s then %s else %s)" (cond_test cond ~ctor_of ~deps_of) body empty

type sql_representation =
  | Sql_text
  | Sql_pieces

let postgresql_numbered = "__sqlgg_postgresql_numbered"

let sql_representation (stmt : Query.t) =
  match stmt.source_parameters, !Gen.params_mode with
  | _ :: _, Some PostgreSQL -> Sql_pieces
  | [], (Some (PostgreSQL | Named | Unnamed | Oracle) | None)
  | _ :: _, (Some (Named | Unnamed | Oracle) | None) -> Sql_text

let make_sql ?(representation = Sql_text) ~to_literal ~join_ctors l =
  let (text, empty, append) =
    match representation with
    | Sql_text -> identity, quote "", " ^ "
    | Sql_pieces -> sprintf "[ `Text (%s) ]", "[]", " @ "
  in
  let quoted s = text (quote s) in
  let rec render l =
    let parts =
      match l with
      | `Text "" :: tl -> quoted "" :: List.filter_map piece tl
      | l -> List.filter_map piece l
    in
    match parts with
    | [] -> empty
    | _ :: _ -> String.concat append parts
  and piece = function
    | `Text "" -> None
    | `Text s -> Some (quoted s)
    | `Bind (bind : Sql_template.bind) ->
      Some (match representation with Sql_pieces -> "[ `Param ]" | Sql_text -> quote bind.original)
    | `SubstIn (param, m) -> Some (text (gen_in_substitution ~to_literal m param))
    | `DynamicIn (name, in_or_not_in, sqls) ->
      Some (sprintf "(match %s with [] -> %s | _ :: _ -> %s)"
        (make_param_name 0 name)
        (quoted @@ String.uppercase_ascii @@ string_of_bool @@ match in_or_not_in with `In -> false | `NotIn -> true)
        (render sqls))
    | `Choice (name, arms) -> Some (render_arms ~is_poly:true name arms)
    | `DynamicSelect (name, arms) -> Some (render_arms ~is_poly:false name arms)
    | `Optional (name, ({ vars; some; none } : _ Sql_template.optional)) ->
      Some (sprintf "(match %s with %s -> %s | %s -> %s)"
        (make_param_name 0 name)
        (match_variant_pattern 0 (Some "Some") (Some vars) ~is_poly:false) (render some)
        (match_variant_pattern 1 (Some "None") None ~is_poly:false) (quoted none))
    | `Cond (cond, body) ->
      Some (render_cond cond (render body) ~empty
        ~ctor_of:(fun id -> join_ctor join_ctors id)
        ~deps_of:(fun pid -> make_param_name 0 pid ^ ".deps"))
    | `SubstTuple (id, Insertion schema) ->
      Some (text (gen_tuple_substitution ~to_literal ~is_row:false (resolve_tuple_label id) schema))
    | `SubstTuple (id, Where_in { value = (types, _); pos = _ }) ->
      let label = resolve_tuple_label id in
      let schema = make_schema_of_tuple_types label types in
      Some (text (sprintf "%s ^ %s ^ %s"
        (quote "(") (gen_tuple_substitution ~to_literal ~is_row:false label schema) (quote ")")))
    | `SubstTuple (id, ValueRows { types; _ }) ->
      let label = resolve_tuple_label id in
      (* TODO: Implement meta for ValueRows *)
      let types = List.map (fun typ -> typ, Meta.empty()) types in
      let schema = make_schema_of_tuple_types label types in
      let empty = schema
        |> List.map (const "NULL")
        |> String.join ", "
        |> sprintf {|"SELECT %s WHERE FALSE"|} in
      let not_empty = gen_tuple_substitution ~to_literal ~is_row:true label schema in
      Some (text (sprintf {|( if %s = [] then %s else ( "VALUES " ^ %s ) )|} label empty not_empty))
    | `Relation name -> Some (relation_field name "sql")
  and render_arms ~is_poly name arms =
    sprintf "(match %s with %s)"
      (make_param_name 0 name)
      (arms
       |> List.mapi (fun i (arm : _ Sql_template.arm) ->
           sprintf "%s -> %s" (match_variant_pattern i arm.ctor.value arm.args ~is_poly) (render arm.sql))
       |> String.concat " | ")
  in
  "(" ^ render l ^ ")"

let render_template representation ~to_literal ~join_ctors template =
  match representation with
  | Sql_text -> make_sql ~to_literal ~join_ctors (Sql_template.fill ~spell:Gen.spell template)
  | Sql_pieces -> make_sql ~representation ~to_literal ~join_ctors template

type callback_build_state = {
  bindings: string list;
  reads: string list;
  static_idx: int;
  attr_n: int;
  idx_expr: string option;
}

let emit_dynamic_select_body ~c ~dynamic_infos ~in_module ~with_callback ~sql_pieces ({ stmt; _ } as q : Query.named) =
  let join_ctors = join_ctors_of_vars stmt.vars in

  let col_ref di = di.param_name in
  let deps_ref di = di.param_name ^ ".deps" in
  let ctor_prefix di = if in_module then "" else di.module_name ^ "." in

  let other_vars = List.filter (function Sql.DynamicSelect _ -> false | _ -> true) stmt.vars in
  let static_count = eval_count_params other_vars in
  let dynamic_counts = dynamic_infos |> List.map (fun di ->
    sprintf "%s.count" (col_ref di)
  ) |> String.concat " + " in

  let find_di_by_pid pid =
    List.find (fun di -> Sql.equal_param_id di.param_id pid) dynamic_infos
  in
  let is_di pid =
    List.exists (fun di -> Sql.equal_param_id di.param_id pid) dynamic_infos
  in

  (* params are bound positionally, so col.set must run exactly where the
     dynamic select occurs among the other vars, not before them;
     indices skip dynamic selects to stay in sync with other_vars *)
  let set_vars_in_order () =
    let set index = function
      | Sql.DynamicSelect (pid, _) -> output "%s.set p;" (col_ref (find_di_by_pid pid)); index
      | var -> set_var stmt index var; index + 1
    in
    let (_ : int) = List.fold_left set 0 stmt.vars in
    ()
  in
  let (_ : string) =
    emit_set_params ~count:(sprintf "%s + %s" static_count dynamic_counts) set_vars_in_order
  in

  let is_blank s = String.equal (String.trim s) "" in
  let to_literal = output_literal_codecs ~src:stmt.src other_vars in

  let rec build_parts acc pending_comma = function
    | [] -> List.rev acc
    | `Text s :: rest ->
      let piece, pending =
        match String.rindex_opt s ',' with
        | Some i when is_blank (String.slice ~first:(i + 1) s) -> String.slice ~last:i s, true
        | _ -> s, false
      in
      let acc = if pending && is_blank piece then acc else quote piece :: acc in
      build_parts acc pending rest
    | `DynamicSelect (pid, _) :: rest when is_di pid ->
      let di = find_di_by_pid pid in
      let dyn_expr =
        if pending_comma then
          sprintf {|(match %s.column with "" -> "" | c -> ", " ^ c)|} (col_ref di)
        else
          sprintf "%s.column" (col_ref di)
      in
      build_parts (dyn_expr :: acc) false rest
    | `Cond (cond, body) :: rest ->
      let Sql_template.Dep_selected (pid, _) = cond in
      let di = find_di_by_pid pid in
      let body_expr =
        match build_parts [] false body with
        | [] -> {|""|}
        | parts -> String.concat " ^ " parts
      in
      let expr =
        render_cond cond body_expr ~empty:(quote "")
          ~ctor_of:(fun dep_id -> ctor_prefix di ^ join_ctor join_ctors dep_id)
          ~deps_of:(fun _ -> deps_ref di)
      in
      build_parts (expr :: acc) pending_comma rest
    | `Relation _ :: _ -> failwith "source parameters cannot be combined with dynamic_select yet"
    | (`Choice _ | `Optional _ | `DynamicSelect _ | `SubstIn _ | `DynamicIn _ | `SubstTuple _) as piece :: rest ->
      let expr = make_sql ~to_literal ~join_ctors [piece] in
      let acc = if pending_comma then expr :: quote "," :: acc else expr :: acc in
      build_parts acc false rest
  in
  let sql_expr = String.concat " ^ " (build_parts [] false sql_pieces) in

  c.c_init ();

  let rec split_schema_multi acc current = function
    | [] -> List.rev ((List.rev current, None) :: acc)
    | Sql.Dynamic (pid, _) :: rest ->
      let di = find_di_by_pid pid in
      split_schema_multi (((List.rev current), Some di) :: acc) [] rest
    | Attr { value = a; _ } :: rest ->
      split_schema_multi acc (a :: current) rest
  in
  let schema_segments = split_schema_multi [] [] stmt.schema in

  let labeled = with_callback && has_row_callback stmt in
  let build_callback_body () =
    let col_idx_at ~base ~offset = match base with
      | None -> string_of_int offset
      | Some var when offset = 0 -> var
      | Some var -> sprintf "(%s + %d)" var offset
    in
    let process_attrs st attrs =
      List.fold_left (fun (st, i) attr ->
        let col_idx = col_idx_at ~base:st.idx_expr ~offset:(st.static_idx + i) in
        let value = sprintf "(%s)" (format_get_column ~row:"row" ~idx:col_idx attr) in
        let read = if labeled then format_labeled_param (name_of attr st.attr_n) value else value in
        ({ st with reads = read :: st.reads; attr_n = st.attr_n + 1 }, i + 1)
      ) (st, 0) attrs |> fst
    in
    let process_dynamic st di =
      let read_var = sprintf "__sqlgg_r_%s" di.param_name in
      let next_var = sprintf "__sqlgg_idx_after_%s" di.param_name in
      let start = col_idx_at ~base:st.idx_expr ~offset:st.static_idx in
      let binding = sprintf "let (%s, %s) = %s.read row %s in " read_var next_var (col_ref di) start in
      { bindings = binding :: st.bindings;
        reads = read_var :: st.reads;
        static_idx = 0;
        attr_n = st.attr_n + 1; idx_expr = Some next_var }
    in
    let process_segment st (attrs, dyn_opt) =
      let st = { (process_attrs st attrs) with static_idx = st.static_idx + List.length attrs } in
      match dyn_opt with None -> st | Some di -> process_dynamic st di
    in
    let init = { bindings = []; reads = []; static_idx = 0; attr_n = 0; idx_expr = None } in
    let final = List.fold_left process_segment init schema_segments in
    let reads = List.rev final.reads in
    String.concat "" (List.rev final.bindings) ^
    if labeled then
      sprintf "callback\n          %s" (String.concat "\n          " reads)
    else
      sprintf "(%s)" (String.concat ", " reads)
  in

  let callback_body = build_callback_body () in

  let full_callback =
    c.c_callback
      ~direct:(sprintf "(fun row -> %s)" callback_body)
      ~fold:(sprintf "(fun row -> r_acc := (%s !r_acc))" callback_body)
      ~list:(sprintf "(fun row -> r_acc := (%s) :: !r_acc)" callback_body)
  in
  let (bind_start, bind_end) = c.c_bind in

  with_src stmt.src ~offset:0 (fun () ->
    output "%sT.%s db" bind_start (select_func_of_kind stmt.kind));
  output "  %s" (query_expr ~sql:(sprintf "(%s)" sql_expr) q);
  output "set_params %s%s" full_callback bind_end

let emit_dynamic_module_select ~module_kind ~dynamic_infos ~sql_pieces ({ stmt; _ } as q : Query.named) =
  if not (supports_module_kind module_kind stmt) then () else
  let annotated_inputs = List.map (fun di -> di.param_name, sprintf "(%s : _ t)" di.param_name) dynamic_infos in
  let with_callback =
    match module_kind, stmt.schema with
    | `List, [Sql.Dynamic _] -> false
    | (`Direct | `Single | `Fold | `List), _ -> has_row_callback stmt
  in
  emit_func ~name:"select" ~has_callback:with_callback ~annotated_inputs ~module_kind stmt
    (fun c -> emit_dynamic_select_body ~c ~dynamic_infos ~in_module:true ~with_callback ~sql_pieces q)

let emit_relation_module representation (source_parameter : Source_parameter.t) =
  let _, builders =
    Stdlib.List.fold_left_map (fun seen (inst : Source_parameter.instance) ->
      let prefix, raw =
        match inst.candidate with
        | Table name -> "table_", Sql.show_table_name name
        | Query { name; sql = _ } -> "query_", name
      in
      let name = prefix ^ String.map (function
        | 'a'..'z' | '0'..'9' | '_' as c -> c
        | 'A'..'Z' as c -> Char.lowercase_ascii c
        | _ -> '_') raw
      in
      let source = Source_parameter.source_name inst.candidate in
      match String_map.find_opt name seen with
      | None -> String_map.add name source seen, (name, inst)
      | Some previous ->
        fail "relation candidates %s and %s both map to the generated name %s for source parameter @%s"
          previous source name source_parameter.name)
      String_map.empty (Source_parameter.instances source_parameter)
  in
  let value name = sprintf "__sqlgg_param_%s" name in
  let kind_tag : Source_parameter.Kind_class.t -> string = function
    | (Int | UInt64 | Text | Blob | Float | Decimal | Bool | Datetime | Json) as kind ->
      Source_parameter.Kind_class.show kind
    | Enum ctors ->
      let spell = String.replace_chars (function
        | 'a'..'z' | 'A'..'Z' | '0'..'9' as c -> String.make 1 c
        | c -> sprintf "_%02x" (Char.code c))
      in
      "Enum_" ^ String.concat "__" (List.map spell ctors)
  in
  let sql_name (name : Sql.table_name) =
    let mark = match !Dialect.selected with MySQL | TiDB -> '`' | SQLite | PostgreSQL -> '"' in
    let ident s =
      let q = String.make 1 mark in
      q ^ String.concat (q ^ q) (String.split_on_char mark s) ^ q
    in
    String.concat "." (List.map ident (option_list name.db @ [ name.tn ]))
  in
  let indices = Source_parameter.indices source_parameter in
  emit_module (relation_module source_parameter.name) (fun () ->
    output "type %s = {" (apply_type "t" (List.mapi (fun k _ -> sprintf "'i%d" k) indices));
    indented (fun () ->
      output "sql : %s;" (match representation with Sql_text -> "string" | Sql_pieces -> "[ `Text of string | `Param ] list");
      output "count : int;";
      output "set : T.params -> unit;";
      List.iteri (fun k -> function
        | Source_parameter.Column i -> output "get_%d : T.row -> int -> 'i%d;" i k
        | Parameter n -> output "bind_%s : T.params -> 'i%d -> unit;" n k
        | Coupling _ -> ())
        indices);
    output "}";
    List.iter (fun (builder, { Source_parameter.candidate; evidence; own_params; _ }) ->
      let names = List.map (fun (p : Source_parameter.own_param) -> p.name) own_params |> unique_by ~key:Fun.id in
      let args = List.map2 (fun label name -> format_labeled_param label (value name)) (relation_labels names) names in
      let type_args = List.map (function
        | Source_parameter.Coupling_kind (_, kind) -> sprintf "[ `%s ]" (kind_tag kind)
        | Column_type _ | Parameter_type _ -> "_") evidence in
      output "let %s : %s =" (inline_values (builder :: args)) (apply_type "t" type_args);
      indented (fun () ->
        output "{";
        indented (fun () ->
          let template =
            match candidate with
            | Table name -> [ `Text (sql_name name) ]
            | Query { sql; name = _ } ->
              let own_vars = List.map (fun { Source_parameter.param; meta; _ } -> Sql.Single (param, meta)) own_params in
              `Text "(" :: Sql_template.of_sql sql own_vars @ [ `Text ")" ]
          in
          output "sql = %s;" (render_template representation ~to_literal:make_to_literal ~join_ctors:[] template);
          output "count = %d;" (List.length own_params);
          let setter opening body =
            output "%s ->" opening;
            indented (fun () -> body (); output "());")
          in
          begin match own_params with
          | [] -> output "set = ignore;"
          | _ :: _ ->
            setter "set = (fun p" (fun () ->
              List.iter (fun { Source_parameter.name; param; meta } ->
                emit_param_value ~meta param.typ (value name)) own_params)
          end;
          List.iter (function
            | Source_parameter.Column_type (i, attr) ->
              output "get_%d = (fun row idx -> %s);" i (format_get_column ~row:"row" ~idx:"idx" attr)
            | Parameter_type (n, (typ, meta)) ->
              setter (sprintf "bind_%s = (fun p %s" n (value n)) (fun () ->
                emit_param_value ~meta typ (value n))
            | Coupling_kind _ -> ())
            evidence);
        output "}"))
      builders)

let emit_sql_with_subst subst (stmt : Query.t) template =
  let to_literal = output_literal_codecs ~src:stmt.src stmt.vars in
  let representation = sql_representation stmt in
  let sql = render_template representation ~to_literal ~join_ctors:(join_ctors_of_vars stmt.vars) template in
  let sql =
    match representation with
    | Sql_text -> sql
    | Sql_pieces -> sprintf "(%s %s)" postgresql_numbered sql
  in
  match subst with
  | [] -> sql
  | vars ->
    output "let __sqlgg_sql =";
    output "  let replace_all ~str ~sub ~by =";
    output "    let rec loop str = match ExtString.String.replace ~str ~sub ~by with";
    output "    | true, str -> loop str";
    output "    | false, s -> s";
    output "    in loop str";
    output "  in";
    output "  let sql = %s in" sql;
    List.iter (fun var -> output "  let sql = replace_all ~str:sql ~sub:(\"%%%%%s%%%%\") ~by:%s in" var var) vars;
    output "  sql";
    output "in";
    "__sqlgg_sql"

let generate_stmt ~name ~annotated_inputs ~return_expr ~module_kind ({ stmt; template; _ } as q : Query.named) =
  if not (supports_module_kind module_kind stmt) then () else
  let has_callback = match module_kind with
    | `Single -> true
    | `Direct | `Fold | `List -> has_row_callback stmt
  in
  emit_func ~name ~has_callback ~annotated_inputs ~module_kind stmt @@ fun c ->
  let empty_exec_result =
    sprintf {|%s { T.affected_rows = 0L; insert_id = None }|} return_expr
  in
  if Props.has Noop stmt.props then begin
    output "ignore db;";
    with_src stmt.src ~offset:0 (fun () -> output "%s" empty_exec_result)
  end else
  let sql = emit_sql_with_subst (Props.substs stmt.props) stmt template in
  let (func, callback) =
    match stmt.schema with
    | [] -> "execute", ""
    | _ ->
      select_func_of_kind stmt.kind,
      match module_kind, stmt.kind with
      | (`Direct | `Fold | `List), Stmt.Select (`Zero_one | `One) -> output_select1_cb stmt
      | _ -> output_schema_binder_labeled stmt
  in
  let unprepared = can_execute_unprepared stmt in
  let params_binder_name = if unprepared then "" else output_params_binder stmt in
  c.c_init ();
  let callback =
    c.c_callback
      ~direct:callback
      ~fold:(sprintf "(fun x -> r_acc := %s x !r_acc)" callback)
      ~list:(sprintf "(fun x -> r_acc := %s x :: !r_acc)" callback)
  in
  let (bind, bind_end) = c.c_bind in
  let exec =
    if unprepared then
      sprintf "T.execute_unprepared db %s%s" (query_expr ~sql q) bind_end
    else
      sprintf "T.%s db %s %s %s%s" func (query_expr ~sql q) params_binder_name callback bind_end
  in
  with_src stmt.src ~offset:0 (fun () ->
    output "%s%s" bind (guard_empty_insertion template ~empty:empty_exec_result exec))

let sanitize_to_variant_name s =
  let normalized =
    let open String in
    s 
    |> lowercase_ascii
    |> map (function 'a'..'z' | 'A'..'Z' | '0'..'9' | '_' as c -> c | _ -> '_')
    |> capitalize_ascii
  in match normalized.[0] with
    | '0'..'9' -> "Num_" ^ normalized
    | _ -> normalized

let enum_ctor_name ctor = vname ~is_poly:true (sanitize_to_variant_name ctor)

let enum_variant_type ctors =
  sprintf "[%s]" (ctors |> List.map enum_ctor_name |> String.concat " | ")

let enum_struct ~variant ctors =
  sprintf {|struct
      type t = %s
      let inj = function %s | s -> failwith (Printf.sprintf "Invalid enum value: %%s" s)
      let proj = function  %s
    end|}
    variant
    (String.concat " "
    (List.map (fun ctor -> sprintf "| \"%s\" -> %s" (String.escaped ctor) (enum_ctor_name ctor)) ctors))
    (String.concat ""
    (List.map (fun ctor -> sprintf "| %s -> \"%s\"" (enum_ctor_name ctor) (String.escaped ctor)) ctors))

let generate_enum_modules stmts = 
  let open Sql.Type.Enum_kind in

  let schemas = List.concat_map (fun (q : Query.named) -> q.stmt.schema) stmts in
  let vars = List.concat_map (fun (q : Query.named) -> q.stmt.vars) stmts in

  let get_enum typ = match typ.Sql.Type.t with 
    | Union { ctors; _ } -> Some ctors
    | Int | Text | Blob | Float | Bool | Json | UInt64
    | Datetime | Decimal _ | FloatingLiteral _ | Any | StringLiteral  _ | Json_path | One_or_all | Row_field _ -> None
  in

  let enum_unless_codec codec typ meta =
    match codec meta with Some _ -> None | None -> get_enum typ
  in

  let schemas_to_enums schemas =
    List.filter_map (fun ({ domain; meta; _ } : Sql.attr) ->
      enum_unless_codec codec_set_param domain meta
    ) schemas
  in

  let schema_columns_to_enums schema_cols =
    let attr_enum attr = option_list (enum_unless_codec codec_get_column attr.domain attr.meta) in
    List.concat_map (function
      | Sql.Attr { value = attr; _ } -> attr_enum attr
      | Dynamic (_, fields) -> List.concat_map (fun f -> attr_enum f.Sql.field_attr) fields
    ) schema_cols
  in

  let rec vars_to_enums vars =
    let enum_opt typ = typ |> get_enum |> option_list in
    let enum_opt_with_meta typ meta = option_list (enum_unless_codec codec_set_param typ meta) in
    List.concat_map (function
      | Single ({ typ; _ }, meta)
      | SingleIn ({ typ; _ }, meta) -> enum_opt_with_meta typ meta
      | TupleList (_,  ValueRows { types; _ }) -> 
        List.concat_map enum_opt types
      | TupleList (_, Where_in { value = (types, _); pos = _ }) ->
        List.concat_map (fun (typ, meta) -> enum_opt_with_meta typ meta) types
      | TupleList (_, Insertion schema) -> schemas_to_enums schema
      | v -> vars_to_enums (Sql.sub_vars v)
    ) vars in

  let relation_enums =
    stmts
    |> List.concat_map (fun (q : Query.named) -> List.concat_map Source_parameter.instances q.stmt.source_parameters)
    |> List.concat_map (fun (inst : Source_parameter.instance) ->
      List.filter_map (fun (p : Source_parameter.own_param) -> enum_unless_codec codec_set_param p.param.typ p.meta)
        inst.own_params
      @ List.filter_map (function
        | Source_parameter.Column_type (_, attr) -> enum_unless_codec codec_get_column attr.domain attr.meta
        | Parameter_type (_, (typ, meta)) -> enum_unless_codec codec_set_param typ meta
        | Coupling_kind _ -> None) inst.evidence)
  in

  Hashtbl.reset enum_ids;
  
  let generate_enum_module enum_count ctors =
    output {|
    module %s = T.Make_enum(%s)
    |}
    (enum_name enum_count)
    (enum_struct ~variant:(enum_variant_type ctors) ctors)
  in

  indented (fun () ->
    let result = schema_columns_to_enums schemas @ vars_to_enums vars @ relation_enums in
    let (_ : int) = List.fold_left (fun acc enum ->
      let ctors = Ctors.elements enum in
      if Hashtbl.mem enum_ids ctors then acc
      else begin
        Hashtbl.add enum_ids ctors acc;
        empty_line ();
        generate_enum_module acc ctors;
        acc + 1
      end) 0 result
    in ())

  
let get_all_dynamic_select_infos ({ name = query_name; stmt; _ } : Query.named) =
  let ds_from_vars = stmt.vars |> List.filter_map (function Sql.DynamicSelect (param_id, ctors) -> Some (param_id, ctors) | _ -> None) in
  let ds_from_schema = stmt.schema |> List.filter_map (function Sql.Dynamic (param_id, fields) -> Some (param_id, fields) | _ -> None) in
  let module_name = match ds_from_vars with
    | [_] -> fun _param_name -> String.capitalize_ascii query_name
    | _ -> fun param_name -> sprintf "%s_%s" (String.capitalize_ascii query_name) param_name
  in
  List.mapi (fun i ((param_id, ctors), (_, schema_fields)) ->
    let param_name = make_param_name i param_id in
    { param_id; module_name = module_name param_name; param_name; ctors; schema_fields }
  ) (List.combine ds_from_vars ds_from_schema)

let generate_dynamic_select_modules stmts =
  List.iter (fun ({ stmt; _ } as q : Query.named) ->
    let all_dis = get_all_dynamic_select_infos q in
    let single_di = List.length all_dis = 1 in
    let sql_pieces = Gen.get_sql q in
    let join_ctors = join_ctors_of_vars stmt.vars in
    let deps_of_field (field : _ Sql.dynamic_field) =
      match field.Sql.join_deps with
      | [] -> "[]"
      | ids -> sprintf "[%s]" (ids |> List.map (join_ctor join_ctors) |> String.concat "; ")
    in
    let brand_decl =
      [ (match join_ctors with
        | [] -> "type brand"
        | ctors -> sprintf "type brand = %s" (ctors |> List.map snd |> String.concat " | "))
      ]
    in
    all_dis |> List.iter (fun di ->
      let module_name = di.module_name in
      let field_sqls = List.find_map (function
        | `DynamicSelect (pid, arms) when Sql.equal_param_id pid di.param_id ->
          Some (List.map (fun (arm : _ Sql_template.arm) -> arm.sql) arms)
        | _ -> None
      ) sql_pieces |> Option.default [] in
      
      let fields = List.map2 (fun ctor field ->
        let name, args = match ctor with
          | Sql.Simple { ctor = ctor_param_id; body = args; _ } -> field_name_of_param_id ctor_param_id, Stdlib.Option.value ~default:[] args
          | Sql.Verbatim (name, _) -> name, []
        in
        { field_name = scoped_field_name name; field_args = args; field_schema = field; field_ctor = ctor }
      ) di.ctors di.schema_fields in
      
      emit_module module_name (fun () ->
        let emit_field { field_name; field_args; field_schema; field_ctor } sql =
          let read_body = sprintf "(fun row idx -> (%s, idx + 1))" (format_get_column ~row:"row" ~idx:"idx" field_schema.Sql.field_attr) in
          let count_expr = eval_count_params field_args in
          let set_helper_name = sprintf "_set_%s" field_name in
          begin match names_of_vars field_args with
          | [] -> output "let %s : _ t =" field_name
          | names -> output "let %s %s : _ t =" field_name (String.concat " " names)
          end;
          indented (fun () ->
            let set_ref =
              if field_args <> [] && has_set_params field_args then begin
                output "let %s p =" set_helper_name;
                indented (fun () ->
                  List.iteri (set_var stmt) field_args;
                  output "()");
                output "in";
                set_helper_name
              end else
                "(fun _p -> ())"
            in
            let column_body = match field_ctor with
              | Sql.Verbatim (_, v) -> quote v
              | Sql.Simple _ ->
                make_sql ~to_literal:(output_literal_codecs ~src:stmt.src field_args) ~join_ctors sql
            in
            output "{";
            indented (fun () ->
              output "set = %s;" set_ref;
              with_codec_src stmt.src ~offset:(fst field_schema.Sql.field_id.pos)
                (codec_get_column field_schema.Sql.field_attr.meta)
                (fun () -> output "read = %s;" read_body);
              output "column = %s;" column_body;
              output "count = %s;" count_expr;
              output "deps = %s;" (deps_of_field field_schema));
            output "}")
        in
        emit_cols_module ~brand_decl
          ~field_names:(List.map (fun f -> f.field_name) fields)
          (fun () -> List.iter2 emit_field fields field_sqls);

        if single_di then begin
          empty_line ();
          emit_dynamic_module_select ~module_kind:`Direct ~dynamic_infos:[di] ~sql_pieces q;
          emit_module_kind_variants stmt (fun module_kind ->
            emit_dynamic_module_select ~module_kind ~dynamic_infos:[di] ~sql_pieces q)
        end);
      empty_line ()
    )
  ) stmts

let generate_source_parameter_modules ~return_expr stmts =
  List.iter (fun ({ name; stmt; _ } as q : Query.named) ->
    match stmt.source_parameters with
    | [] -> ()
    | _ :: _ as source_parameters ->
      let kinds = List.filter (fun module_kind -> supports_module_kind module_kind stmt) [`Single; `Fold; `List] in
      let names = List.map (fun (source_parameter : Source_parameter.t) -> source_parameter.name) source_parameters in
      let modules = List.map relation_module names in
      let taken = Props.substs stmt.props @ List.filter (fun v -> not (List.exists (String.equal v) names)) (names_of_vars stmt.vars) in
      let labels = relation_labels ~taken names in
      let homes =
        relation_labels labels
          ~taken:(List.map String.uncapitalize_ascii (modules @ List.map module_kind_name kinds))
      in
      let annotated_inputs =
        let indices = List.concat_map Source_parameter.indices source_parameters in
        let variable index =
          sprintf "'i%d" (fst (List.findi (fun _ other -> Source_parameter.equal_index index other) indices))
        in
        List.map2 (fun (source_parameter : Source_parameter.t) label ->
          let typ = apply_type (relation_module source_parameter.name ^ ".t") (List.map variable (Source_parameter.indices source_parameter)) in
          source_parameter.name, sprintf "~%s:(%s : %s)" label (relation_chosen source_parameter.name) typ) source_parameters labels
      in
      empty_line ();
      emit_module (String.capitalize_ascii name) (fun () ->
        List.iter (emit_relation_module (sql_representation stmt)) source_parameters;
        empty_line ();
        List.iter (fun module_kind ->
          let body () = generate_stmt ~name:"select" ~annotated_inputs ~return_expr ~module_kind q in
          match module_kind with
          | `Direct -> body ()
          | `Single | `Fold | `List -> emit_module_annotated (module_kind_name module_kind) body)
          (`Direct :: kinds);
        List.iter2 (fun home source_parameter_module -> output "module %s = %s" (String.capitalize_ascii home) source_parameter_module)
          homes modules))
    stmts

let generate_stmt_wrapper ~return_expr ~module_kind ({ name; stmt; _ } as q : Query.named) =
  if stmt.source_parameters <> [] then () else
  let name = String.uncapitalize_ascii name in
  match get_all_dynamic_select_infos q with
  | [] -> generate_stmt ~name ~annotated_inputs:[] ~return_expr ~module_kind q
  | [_] -> ()
  | _ :: _ :: _ as dynamic_infos ->
    if supports_module_kind module_kind stmt then
      let annotated_inputs =
        List.map (fun di -> di.param_name, sprintf "(%s : _ %s.t)" di.param_name di.module_name) dynamic_infos in
      emit_func ~name ~has_callback:(has_row_callback stmt) ~annotated_inputs ~module_kind stmt (fun c ->
        emit_dynamic_select_body ~c ~dynamic_infos ~in_module:false ~with_callback:true
          ~sql_pieces:(Gen.get_sql q) q)

let generate_direct_body ~io stmts =
  let stmts = List.map (fun ({ stmt; _ } as query : Query.named) ->
    match stmt.source_parameters with
    | [] -> query
    | first :: _ as source_parameters ->
      if List.exists (function Sql.Dynamic _ -> true | Attr _ -> false) stmt.schema then
        fail "source parameters cannot be combined with dynamic_select yet (at @%s)" first.name;
      let variation = Hashtbl.create 8 in
      let unsupported_at (start, stop) message =
        if 0 <= start && start < stop && stop <= String.length stmt.sql then
          fail "%s (at %s)" message (String.sub stmt.sql start (stop - start))
        else
          fail "%s (in %s)" message query.name
      in
      let note key typ codec =
        match Hashtbl.find_opt variation key with
        | None -> Hashtbl.add variation key (`Uniform (typ, codec))
        | Some (`Uniform (first_type, first_codec))
            when not (Type.equal first_type typ && Stdlib.Option.equal String.equal first_codec codec) ->
          begin match key with
          | `Field _ -> Hashtbl.replace variation key `Varying
          | `Occurrence (Source_parameter.List_element (pos, _)) ->
            unsupported_at pos "the type of the values of this list depends on a source parameter, not supported yet"
          | `Occurrence (Anonymous pos) ->
            unsupported_at pos "name this parameter, its type depends on a source parameter"
          end
        | Some (`Uniform _ | `Varying) -> ()
      in
      List.iter (fun (inst : Source_parameter.instance) ->
        List.iter (function
          | Source_parameter.Column_type (_, attr) as item ->
            note (`Field (Source_parameter.index item)) attr.domain (codec_get_column attr.meta)
          | Parameter_type (_, (typ, meta)) as item ->
            note (`Field (Source_parameter.index item)) typ (codec_set_param meta)
          | Coupling_kind _ -> ()) inst.evidence;
        List.iter (fun ({ occurrence; domain; meta } : Source_parameter.parameter_variation) ->
          note (`Occurrence occurrence) domain (codec_set_param meta)) inst.parameter_variations)
        (List.concat_map Source_parameter.instances source_parameters);
      let keep item =
        match Source_parameter.index item with
        | Coupling _ -> true
        | (Column _ | Parameter _) as index ->
          match Hashtbl.find variation (`Field index) with
          | `Uniform _ -> false
          | `Varying -> true
      in
      let narrowed (inst : Source_parameter.instance) = { inst with evidence = List.filter keep inst.evidence } in
      let narrow (source_parameter : Source_parameter.t) =
        { source_parameter with instances = (narrowed (fst source_parameter.instances), List.map narrowed (snd source_parameter.instances)) }
      in
      { query with stmt = { stmt with source_parameters = List.map narrow source_parameters } })
    stmts
  in
  let return_expr =
    match io with
    | `Generated_module -> "IO.return"
    | `Traits_module -> "T.IO.return"
  in
  if List.exists (fun ({ stmt; _ } : Query.named) ->
    match sql_representation stmt with Sql_pieces -> true | Sql_text -> false) stmts then begin
    empty_line ();
    output "open struct";
    indented (fun () ->
      output "let %s pieces =" postgresql_numbered;
      indented (fun () ->
        output "let sql = Buffer.create 128 in";
        output "let (_ : int) =";
        indented (fun () ->
          output "List.fold_left (fun n -> function";
          indented (fun () ->
            output "| `Text s -> Buffer.add_string sql s; n";
            output {|| `Param -> Buffer.add_char sql '$'; Buffer.add_string sql (string_of_int n); n + 1)|});
          output "1 pieces");
        output "in";
        output "Buffer.contents sql"));
    output "end"
  end;
  generate_enum_modules stmts;
  generate_dynamic_select_modules stmts;
  generate_source_parameter_modules ~return_expr stmts;
  empty_line ();
  List.iter (generate_stmt_wrapper ~return_expr ~module_kind:`Direct) stmts

type 'migration migration_output =
  | Function_list of 'migration list
  | Typed_plan of {
      baseline : string option;
      migrations : (string * 'migration) list;
    }

let output_migrations = function
  | Function_list migrations -> migrations
  | Typed_plan { migrations; _ } -> List.map snd migrations

let generate ~gen_io ~migrations name stmts =
  let (traits, io) =
    match gen_io with
    | true -> "Sqlgg_traits.M_io", "T.IO"
    | false -> "Sqlgg_traits.M", "Sqlgg_io.Blocking"
  in
  let typed_plan =
    match migrations with
    | Some (Typed_plan _) -> true
    | None | Some (Function_list _) -> false
  in
  output "module %s (T : %s) = struct" (String.capitalize_ascii name) traits;
  empty_line ();
  inc_indent ();
  if not typed_plan then output "module IO = %s" io;
  generate_direct_body
    ~io:(if typed_plan then `Traits_module else `Generated_module)
    stmts;
  [`Single; `Fold; `List]
  |> List.filter (fun module_kind ->
    List.exists (fun ({ stmt; _ } : Query.named) ->
      match stmt.source_parameters with
      | [] -> supports_module_kind module_kind stmt
      | _ :: _ -> false) stmts)
  |> List.iteri (fun i module_kind ->
    if i > 0 then output "";
    emit_module_annotated (module_kind_name module_kind) (fun () ->
      List.iter
        (generate_stmt_wrapper
           ~return_expr:(if typed_plan then "T.IO.return" else "IO.return")
           ~module_kind)
        stmts)
  );
  Option.may (fun migration_output ->
    match migration_output with
    | Function_list migrations ->
        output "let migrations = [";
        inc_indent ();
        List.iter (fun (n, _) ->
          output "(%s, apply_%s, revert_%s);" (quote n) n n;
        ) migrations;
        dec_indent ();
        output "]";
        empty_line ()
    | Typed_plan { baseline; migrations } ->
        let parse_generated id =
          sprintf "(Sqlgg_migrations.Migration_id.parse_generated ~id:%s)" (quote id)
        in
        (match baseline with
         | None -> output "let baseline = None"
         | Some id ->
             output "let baseline =";
             indented (fun () -> output "Some %s" (parse_generated id)));
        empty_line ();
        output "let migration_plan :";
        indented (fun () ->
          indented (fun () ->
            output
              "([ `WR ] T.connection -> T.execute_response T.IO.future)";
            output "Sqlgg_migrations.Migration.t";
            output "list ="));
        indented (fun () ->
          output "[";
          indented (fun () ->
            List.iter
              (fun (id, (migration_name, migration)) ->
                match migration.Gen_migrations.revert with
                | None ->
                    output "Sqlgg_migrations.Migration.irreversible";
                    indented (fun () ->
                      output "%s" (parse_generated id);
                      output "~apply:apply_%s;" migration_name)
                | Some _ ->
                    output "Sqlgg_migrations.Migration.reversible";
                    indented (fun () ->
                      output "%s" (parse_generated id);
                      output "~apply:apply_%s" migration_name;
                      output "~revert:revert_%s;" migration_name))
              migrations);
          output "]");
        empty_line ()
  ) migrations;
  dec_indent ();
  output "end (* module %s *)" (String.capitalize_ascii name)

module Generator_base = struct

  type t = unit

  let start () = ()

  let comment = comment

  let empty_line = empty_line
end

module Generator = struct
  include Generator_base
  let generate () name stmts = generate ~gen_io:false ~migrations:None name stmts
end

module Generator_io = struct
  include Generator_base
  let generate () name stmts = generate ~gen_io:true ~migrations:None name stmts
end

module Header = Gen.Make(Generator_io)

let generate_migrations name migration_output =
  let named migrations =
    let apply_prefix = "apply_" in
    let names =
      List.mapi
        (fun index (m : Gen_migrations.migration) ->
          apply_prefix ^ Query.name m.props m.kind index)
        migrations
      |> Name.idents ~prefix:apply_prefix
      |> List.map (fun name ->
        String.sub
          name
          (String.length apply_prefix)
          (String.length name - String.length apply_prefix))
    in
    List.map2
      (fun name migration -> name, migration)
      names
      migrations
  in
  let migration_output =
    match migration_output with
    | Function_list migrations -> Function_list (named migrations)
    | Typed_plan { baseline; migrations } ->
      let ids, migrations = List.split migrations in
      Typed_plan { baseline; migrations = List.combine ids (named migrations) }
  in
  let step_stmt fn_name ({ sql; src } : Gen_migrations.step) =
    { (Query.verbatim ~props:[ Props.Name fn_name ] (String.concat ";\n" sql)) with src }
  in
  let stmts =
    match migration_output with
    | Function_list migrations ->
        List.concat_map
          (fun (name, (m : Gen_migrations.migration)) ->
            let revert =
              match m.revert with
              | None ->
                  Query.verbatim ~props:[ Props.Name ("revert_" ^ name); Props.Noop ] ""
              | Some step -> step_stmt ("revert_" ^ name) step
            in
            [ step_stmt ("apply_" ^ name) m.apply; revert ])
          migrations
    | Typed_plan { migrations; _ } ->
        List.concat_map
          (fun (_, (name, (m : Gen_migrations.migration))) ->
            let apply = step_stmt ("apply_" ^ name) m.apply in
            match m.revert with
            | None -> [ apply ]
            | Some step -> [ apply; step_stmt ("revert_" ^ name) step ])
          migrations
  in
  Option.may (Header.generate_header ()) !Sqlgg_config.gen_header;
  generate
    ~gen_io:true
    ~migrations:(Some migration_output)
    name
    (List.mapi Query.named stmts)
