open Jsonkit.Primitives

type t = {
  table : Sql.table;
  builder : string;
}
[@@deriving to_json, jsonschema]

let make ((name, _) as table) =
  let normalized =
    String.map (function
      | 'a'..'z' | '0'..'9' | '_' as c -> c
      | 'A'..'Z' as c -> Char.lowercase_ascii c
      | _ -> '_') (Sql.show_table_name name)
  in
  { table; builder = "table_" ^ normalized }

let of_json json =
  let module Stored = struct
    type t = { table : Sql.table } [@@deriving of_json] [@@json.allow_extra_fields]
  end in
  make (Stored.of_json json).table

type error = Name_collision of { builder : string; first : string; second : string }

let show_error (Name_collision { builder; first; second }) =
  Printf.sprintf "relation candidates %s and %s both map to the generated name %s" first second builder

let source_name c = Sql.show_table_name (fst c.table)

let all () =
  let module Builders = Map.Make (String) in
  List.fold_left (fun acc candidate ->
    Result.bind acc (fun (seen, kept) ->
      match Builders.find_opt candidate.builder seen with
      | Some previous ->
        Error (Name_collision {
          builder = candidate.builder;
          first = source_name previous;
          second = source_name candidate })
      | None -> Ok (Builders.add candidate.builder candidate seen, candidate :: kept)))
    (Ok (Builders.empty, [])) (List.rev_map make (Tables.all ()))
  |> Result.map (fun (_, kept) -> List.rev kept)
