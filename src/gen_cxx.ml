(* C++ code generation *)

open Printf
open ExtLib
open Sqlgg
open Prelude

open Gen
open Sql

module Values = struct

let names = List.map fst
let join = String.concat ", "
let inline = join $ names
let to_string = join $ (List.map (fun (n,t) -> t ^ " " ^ n))
let inject = List.map (fun v -> v.vname, v.vtyp)

end

let rec freshname name scope =
  match List.find_all ((=) name) scope with
  | [] -> name
  | _ -> freshname (name ^ "_") scope

let quote = String.replace_chars (function '\n' -> "\\n\\\n" | '\r' -> "" | '"' -> "\\\"" | c -> String.make 1 c)
let quote s = "\"" ^ quote s ^ "\""

let quote_comment_inline = String.replace_chars (function '\n' -> "\n// " | c -> String.make 1 c)
let comment () fmt = Printf.ksprintf (indent_endline $ quote_comment_inline $ (^) "// ") fmt
let empty_line () = emit "\n"
let open_curly () = output "{"; inc_indent ()
let close_curly fmt = dec_indent (); indent "}"; print fmt
let start_struct name =
   output "struct %s" name;
   open_curly ()
let end_struct name =
   close_curly "; // struct %s" name;
   empty_line ()
let out_public () = dec_indent(); output "public:"; inc_indent()
let out_private () = dec_indent(); output "private:"; inc_indent()

module L = struct
  let as_api_type (domain : Type.t) =
    match domain.t with
    | Compound _ | Row_field _
    | Union _ | StringLiteral _ | FloatingLiteral _ | Decimal { precision = Some _; _ } ->
      raise (Unsupported_type domain)
    | Int | UInt64 | Text | Blob | Float | Bool | Datetime | Decimal { precision = None; _ }
    | Json_path | One_or_all | Json | Any -> Type.type_name domain

  let as_lang_type t = "typename Traits::" ^ as_api_type t
end

module T = Translate(L)

open L
open T

let column_action action attr index =
  let typ = as_api_type attr.domain in
  let name = name_of attr index in
  output "Traits::%s_column_%s(row, %u, %s);" action typ index name

let func head name args ?tail k =
  let tail = match tail with
  | Some s -> " " ^ s
  | None -> ""
  in
  let head = match head with "" -> "" | s -> s ^ " " in
  output "%s%s(%s)%s" head name (Values.to_string args) tail;
  open_curly ();
  k ();
  close_curly ""

let set_param arg index param =
  output "Traits::set_param(%s, %s, %u);"
(*     (param_type_to_string t) *)
    arg
    (make_param_name index param.id)
    index

let output_value_defs vals =
  vals |> List.iter (fun (name,t) -> output "%s %s;" t name)

let output_schema_binder _ schema =
  out_private ();
  let name = "output" in
  output "template <class T>";
  start_struct name;

  let vals = Values.inject @@ schema_to_values schema in
  output_value_defs vals;
  empty_line ();

  output "enum { count = %u };" (List.length schema);
  empty_line ();

  let mthd action active =
    func "void" action
      (["row","typename Traits::row"] @ (if active then ["result","T"] else []))
      (fun () ->
        List.iteri (fun index attr -> column_action action attr index) schema;
        if active then output "result(%s);" (Values.inline vals)
      )
  in

  mthd "get" true;
  mthd "bind" false;

  end_struct name;
  name

let output_schema_binder index schema =
  match schema with
  | [] -> None
  | _ -> Some (output_schema_binder index schema)

let make_const_values = List.map (fun (name,t) -> name, sprintf "%s const&" t)

(*
let output_schema_data index schema =
  out_public ();
  let name = "data" in
  start_struct name;
  schema |> schema_to_values |> output_value_defs;
  end_struct name
*)

let value_inits vals =
  match vals with
  | [] -> ""
  | _ -> sprintf ": %s" (String.concat "," (List.map (fun (name,_) -> sprintf "%s(%s)" name name) vals))

let struct_params name values k =
  start_struct name;
  output_value_defs values;
  empty_line ();
  k ();
  end_struct name

let struct_ctor name values k =
  struct_params name values (fun () ->
    func "" name values ~tail:(value_inits values) identity;
    empty_line ();
    k ())

let output_params_binder _ params =
  out_private ();
  let name = "params" in
  let values = Values.inject @@ all_params_to_values params in
  struct_ctor name (make_const_values values) (fun () ->
    comment () "binding slots in a query (one param may be bound several times)";
    output "enum { count = %u };" (List.length params);
    empty_line ();
    let arg = freshname "target" (name :: Values.names values) in
    output "template <class T>";
    func "void" "set_params" [arg,"T&"] (fun () -> List.iteri (set_param arg) params);
    empty_line ()
  );
  name

let output_params_binder index params =
  match params with
  | [] -> "typename Traits::no_params"
  | _ -> output_params_binder index params

type t = unit

let start () = ()

let make_stmt index ({ name; stmt; _ } as q : Query.named) =
   let sql = quote (get_sql_string_only q) in
   let params = params_only stmt.vars in
   struct_params name ["stmt","typename Traits::statement"] (fun () ->
    func "" name ["db","typename Traits::connection"] ~tail:(sprintf ": stmt(db,SQLGG_STR(%s))" sql) identity;
   let schema = List.concat_map (function
    | Sql.Attr { value = attr; _ } -> [attr]
    | Dynamic _ -> failwith "Dynamic columns not supported in cxx") stmt.schema in
   let schema_binder_name = output_schema_binder index schema in
   let params_binder_name = output_params_binder index params in
   out_public ();
   if (Option.is_some schema_binder_name) then output "template<class T>";
   let values = Values.inject @@ all_params_to_values params in
   let result = match schema_binder_name with None -> [] | Some _ -> ["result","T"] in
   let all_params = (make_const_values values) @ result in
   let inline_params = Values.inline (make_const_values values) in
   func "bool" "operator()" all_params (fun () ->
    begin match schema_binder_name with
    | None -> output "return stmt.execute(%s(%s));" params_binder_name inline_params
    | Some schema_name -> output "return stmt.select(result,%s<T>(),%s(%s));"
          schema_name params_binder_name inline_params
    end);
   );
   name

let make_all name names =
  List.iter (fun name -> output "%s %s;" name name) names;
  empty_line ();
  let tail = match names with
  | [] -> ""
  | _ -> ": " ^ (String.concat ", " (List.map (fun name -> sprintf "%s(db)" name) names))
  in
  func "" name ["db","typename Traits::connection"] ~tail identity

let generate () name stmts =
  output "#pragma once";
  empty_line ();
  output "template <class Traits>";
  start_struct name;
  let names = List.mapi (with_type_error_context ~generator:"C++" make_stmt) stmts in
  make_all name names;
  end_struct name
