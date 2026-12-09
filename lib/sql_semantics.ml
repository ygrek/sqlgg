(* The questions inference asks a dialect, one module per question. *)

module Outer_join_padding = struct type t = Null | Type_default [@@deriving eq, hash, enumerate] end

module Null_in_membership = struct
  type t =
    | Null_is_unknown (* NULL IN (1, 2) is NULL, and so is 1 IN (2, NULL) *)
    | Null_matches_nothing (* NULL IN (1, NULL) is false *)
    | Null_matches_null (* NULL IN (1, NULL) is true *)
  [@@deriving eq, hash, show { with_path = false }, enumerate]
end

module Nonnullable_write = struct type t = Reject | Replace_with_default [@@deriving eq, hash] end
module Implicit_column_nullability = struct type t = Strict | Nullable [@@deriving eq, hash] end
module Nullable_scope = struct type t = Any_type | Scalar_types [@@deriving eq, hash, enumerate] end
module Key_uniqueness = struct type t = Enforced | Not_enforced [@@deriving eq, hash] end
module Omitted_insert_column = struct
  type t = Requires_declared_default | Filled_with_type_default [@@deriving eq, hash]
end
module Empty_aggregate = struct type t = Null | Type_default [@@deriving eq, hash] end
module Where_alias_visibility = struct
  type t = Source_columns_only | Select_aliases_visible [@@deriving eq, hash]
end

module Clickhouse_setting = struct
  type name =
    | Join_use_nulls [@as "join_use_nulls"]
    | Transform_null_in [@as "transform_null_in"]
    | Insert_null_as_default [@as "insert_null_as_default"]
    | Data_type_default_nullable [@as "data_type_default_nullable"]
    | Aggregate_functions_null_for_empty [@as "aggregate_functions_null_for_empty"]
  [@@deriving of_string, show, eq, json, jsonschema]

  type value = Disabled [@as "0"] | Enabled [@as "1"]
  [@@deriving of_string, show, eq, json, jsonschema]

  type t = { name : name; value : value }
  [@@deriving show, eq, json, jsonschema]
end
