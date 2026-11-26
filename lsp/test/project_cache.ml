open Sqlgg_lsp

let () =
  let directory = Sys.argv.(1) in
  let path = Filename.concat directory "q.sql" in
  let config = Filename.concat directory "sqlgg.json" in
  let cache = Document.Cache.create () in
  let check_schema_type timestamp specification =
    Out_channel.with_open_text config (fun output ->
      Printf.fprintf output {|{"dialect":"%s","schema":["schema.sql"]}|} specification);
    Unix.utimes config timestamp timestamp;
    match Document.analyze ~cache ~path "SELECT id FROM items;" with
    | Error error -> print_endline (Project.error_message error)
    | Ok document ->
      match document.statements with
      | [| { stmt = { outcome = Checked { schema = [ attr ]; _ }; _ }; _ } |] ->
        print_endline (Sqlgg.Sql.Type.show attr.domain)
      | _ -> failwith "expected one checked statement with one result column"
  in
  check_schema_type 1. "clickhouse";
  check_schema_type 2. "clickhouse,data_type_default_nullable=1";
  check_schema_type 3. "clickhouse,data_type_default_nullable=2";
  check_schema_type 4. "clickhouse"
