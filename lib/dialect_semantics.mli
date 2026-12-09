(** A dialect together with every semantic dimension inference depends on. *)
type t = private {
  dialect : Dialect.t;
  outer_join_padding : Sql_semantics.Outer_join_padding.t;
  null_in_membership : Sql_semantics.Null_in_membership.t;
  nonnullable_write : Sql_semantics.Nonnullable_write.t;
  implicit_column_nullability : Sql_semantics.Implicit_column_nullability.t;
  nullable_scope : Sql_semantics.Nullable_scope.t;
  key_uniqueness : Sql_semantics.Key_uniqueness.t;
  omitted_insert_column : Sql_semantics.Omitted_insert_column.t;
  empty_aggregate : Sql_semantics.Empty_aggregate.t;
  where_alias_visibility : Sql_semantics.Where_alias_visibility.t;
} [@@deriving eq, hash]

val default : Dialect.t -> t

(** MySQL, SQLite and TiDB outside strict mode replace a NULL written into a NOT NULL column
    with the column default; the other dialects are left unchanged. *)
val with_non_strict_writes : t -> t

type error =
  | Unknown_dialect of string
  | Settings_not_supported of Dialect.t  (** only ClickHouse takes settings *)
  | Malformed_setting of string  (** not [name=value] *)
  | Unknown_setting of string
  | Invalid_setting_value of { setting : string; value : string }

(** Parses [name] or [clickhouse,setting=value,...]. *)
val parse : string -> (t, error) result

val apply_clickhouse_settings : t -> Sql_semantics.Clickhouse_setting.t list -> t

val function_names : t -> string list

val error_message : error -> string
