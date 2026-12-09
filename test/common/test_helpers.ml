open Sqlgg

let messages diagnostics =
  String.concat "; " (List.map (fun (d : Analysis.diagnostic) -> d.message) diagnostics)

let get_ok = function
  | Ok value -> value
  | Error (first, rest) -> OUnit2.assert_failure (messages (first :: rest))

let semantics = Dialect_semantics.default Dialect.MySQL

let context sql =
  get_ok
    (Result.map_error (fun (_, first, rest) -> first, rest)
       (Analysis.context_of_schema_sql ~dialect:(Analysis.Unchecked semantics) sql))

let compile_all sql =
  List.iter
    (fun statement -> ignore (Compile.statement ~semantics ~dynamic_select:Props.Off statement : Compile.outcome))
    (Statements.split ~semantics sql)

let statement sql = List.hd (Statements.split ~semantics sql)

let parse ?allow_extensions sql = Analysis.parse ?allow_extensions ~semantics (statement sql)

let analyze ?allow_extensions ~context sql =
  Analysis.analyze ?allow_extensions ~semantics ~context (statement sql)
