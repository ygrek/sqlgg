open Sqlgg

type t = {
  schema_files : string list;
  semantics : Dialect_semantics.t;
  watch_paths : string list;
}

let default = { schema_files = []; semantics = Dialect_semantics.default Dialect.MySQL; watch_paths = [] }

type config = {
  schema : string list [@default []];
  dialect : string [@default Dialect.to_string default.semantics.dialect];
} [@@deriving of_yojson { strict = false }]

type error =
  | Read_config of string
  | Invalid_config of { path : string; message : string }
  | Invalid_dialect of { path : string; error : Dialect_semantics.error }

let error_message = function
  | Read_config message -> message
  | Invalid_config { path; message } -> path ^ ": invalid project configuration: " ^ message
  | Invalid_dialect { path; error } -> path ^ ": " ^ Dialect_semantics.error_message error

let locate path =
  let rec find_config_opt dir =
    let config = Filename.concat dir "sqlgg.json" in
    if Sys.file_exists config then Some config
    else
      let parent = Filename.dirname dir in
      if String.equal parent dir then None else find_config_opt parent
  in
  find_config_opt (Filename.dirname path)

let load config_path =
  let root = Filename.dirname config_path in
  let expand schema =
    let path = if Filename.is_relative schema then Filename.concat root schema else schema in
    let directory = Filename.dirname path in
    let pattern =
      Re.compile
        (Re.Glob.glob ~anchored:true ~pathname:false ~period:false
          (Filename.basename path))
    in
    let files =
      match Sys.readdir directory with
      | exception Sys_error _ -> []
      | entries ->
        Array.to_list entries
        |> List.filter (Re.execp pattern)
        |> List.sort String.compare
        |> List.map (Filename.concat directory)
    in
    files, directory
  in
  match config_of_yojson (Yojson.Safe.from_file config_path) with
  | Ok { schema; dialect } ->
    Dialect_semantics.parse dialect
    |> Result.map_error (fun error -> Invalid_dialect { path = config_path; error })
    |> Result.map (fun semantics ->
      let file_groups, directories = List.split (List.map expand schema) in
      { schema_files = List.concat file_groups; semantics; watch_paths = config_path :: directories })
  | Error message | exception Yojson.Json_error message ->
    Error (Invalid_config { path = config_path; message })
  | exception Sys_error message -> Error (Read_config message)
