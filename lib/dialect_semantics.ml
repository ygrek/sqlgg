open Sql_semantics

type t = {
  dialect : Dialect.t [@main];
  outer_join_padding : Outer_join_padding.t [@default Outer_join_padding.Null];
  null_in_membership : Null_in_membership.t [@default Null_in_membership.Null_is_unknown];
  nonnullable_write : Nonnullable_write.t [@default Nonnullable_write.Reject];
  implicit_column_nullability : Implicit_column_nullability.t [@default Implicit_column_nullability.Nullable];
  nullable_scope : Nullable_scope.t [@default Nullable_scope.Any_type];
  key_uniqueness : Key_uniqueness.t [@default Key_uniqueness.Enforced];
  omitted_insert_column : Omitted_insert_column.t [@default Omitted_insert_column.Requires_declared_default];
  empty_aggregate : Empty_aggregate.t [@default Empty_aggregate.Null];
  where_alias_visibility : Where_alias_visibility.t [@default Where_alias_visibility.Source_columns_only];
} [@@deriving make, eq, hash]

let default : Dialect.t -> t = function
  | (MySQL | PostgreSQL | TiDB) as dialect -> make dialect
  | SQLite -> make ~where_alias_visibility:Select_aliases_visible SQLite
  | ClickHouse ->
    make ~outer_join_padding:Type_default ~null_in_membership:Null_matches_nothing
      ~implicit_column_nullability:Strict ~nullable_scope:Scalar_types ~key_uniqueness:Not_enforced
      ~omitted_insert_column:Filled_with_type_default ~empty_aggregate:Type_default
      ~where_alias_visibility:Select_aliases_visible ClickHouse

let with_non_strict_writes semantics =
  match semantics.dialect with
  | MySQL | SQLite | TiDB ->
    { semantics with nonnullable_write = Sql_semantics.Nonnullable_write.Replace_with_default }
  | PostgreSQL | ClickHouse -> semantics

type error =
  | Unknown_dialect of string
  | Settings_not_supported of Dialect.t
  | Malformed_setting of string
  | Unknown_setting of string
  | Invalid_setting_value of { setting : string; value : string }

let apply_setting semantics { Clickhouse_setting.name; value } =
  let choose disabled enabled =
    match value with Disabled -> disabled | Enabled -> enabled
  in
  match name with
  | Join_use_nulls ->
    { semantics with outer_join_padding = Outer_join_padding.(choose Type_default Null) }
  | Transform_null_in ->
    { semantics with null_in_membership = Null_in_membership.(choose Null_matches_nothing Null_matches_null) }
  | Insert_null_as_default ->
    { semantics with nonnullable_write = Nonnullable_write.(choose Reject Replace_with_default) }
  | Data_type_default_nullable ->
    { semantics with implicit_column_nullability = Implicit_column_nullability.(choose Strict Nullable) }
  | Aggregate_functions_null_for_empty ->
    { semantics with empty_aggregate = Empty_aggregate.(choose Type_default Null) }

let apply_clickhouse_settings semantics settings = List.fold_left apply_setting semantics settings

let parse specification =
  let open Clickhouse_setting in
  let parse_setting semantics raw_setting =
    match ExtString.String.split raw_setting "=" with
    | exception ExtString.Invalid_string -> Error (Malformed_setting raw_setting)
    | name, value ->
      match name_of_string name, value_of_string value with
      | Some name, Some value -> Ok (apply_setting semantics { name; value })
      | None, _ -> Error (Unknown_setting name)
      | Some _, None -> Error (Invalid_setting_value { setting = name; value })
  in
  match ExtString.String.nsplit specification "," with
  | [] -> Error (Unknown_dialect specification)
  | dialect_name :: raw_settings ->
    match Dialect.of_string dialect_name, raw_settings with
    | None, _ -> Error (Unknown_dialect dialect_name)
    | Some dialect, [] -> Ok (default dialect)
    | Some ((MySQL | PostgreSQL | SQLite | TiDB) as dialect), _ :: _ -> Error (Settings_not_supported dialect)
    | Some ClickHouse, _ :: _ ->
      List.fold_left (fun semantics raw_setting ->
        Result.bind semantics (fun semantics -> parse_setting semantics raw_setting))
        (Ok (default ClickHouse)) raw_settings

let function_names { dialect; _ } =
  match dialect with
  | MySQL | PostgreSQL | SQLite | TiDB -> Sql.Function.names ()
  | ClickHouse ->
    Clickhouse_function.names @ Sql.Function.names ()
    |> Prelude.unique_by ~key:String.lowercase_ascii
    |> List.sort String.compare

let error_message = function
  | Unknown_dialect dialect -> Printf.sprintf "Unknown dialect: %s" dialect
  | Settings_not_supported dialect ->
    Printf.sprintf "dialect %s does not accept settings" (Dialect.to_string dialect)
  | Malformed_setting setting ->
    Printf.sprintf "malformed ClickHouse setting %S (expected name=value)" setting
  | Unknown_setting setting ->
    Printf.sprintf "unknown ClickHouse setting %S" setting
  | Invalid_setting_value { setting; value } ->
    Printf.sprintf "invalid value %S for ClickHouse setting %s (expected 0 or 1)" value setting
