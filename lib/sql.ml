(** *)

open Printf
open ExtLib
open Prelude
open Jsonkit.Primitives

module Pos = struct
  type t = int * int [@@deriving show, eq, ord, json, jsonschema]

  let contains (start, stop) offset = offset >= start && offset < stop
  let covers (start, stop) offset = offset >= start && offset <= stop
  let shift offset (start, stop) = offset + start, offset + stop
  let is_empty (start, stop) = stop <= start
  let nonempty pos = if is_empty pos then None else Some pos
  let span (start, _) (_, stop) = start, stop

  let find_innermost_by_opt includes offset candidates =
    let width (_, (start, stop)) = stop - start in
    Seq.fold_left (fun best ((_, pos) as candidate) ->
      if not (includes pos offset) then best
      else
        match best with
        | Some found when width found <= width candidate -> best
        | Some _ | None -> Some candidate) None candidates

  let find_innermost_opt offset candidates =
    find_innermost_by_opt contains offset candidates
end

type 'a located  = { value : 'a; pos : Pos.t } [@@deriving show, make, map, eq, json, jsonschema]
type 'a collated = { collated: 'a; collation: string located option } [@@deriving show, make, eq, json, jsonschema]

let dummy_pos : Pos.t = (0, 0)
let dummy_loc value = { value; pos = dummy_pos }

module Type =
struct

  module Enum_kind = struct

    module Ctors =  struct
      include String_set

      let pp fmt s =
        Format.fprintf fmt "{%s}"
          (String.concat "; " (elements s))
    end

    type t = Ctors.t [@@deriving eq, show{with_path=false}, json, jsonschema]

    let make ctors = Ctors.of_list ctors
  end

  type union = { ctors: Enum_kind.t; is_closed: bool } [@@deriving eq, show{with_path=false}, json, jsonschema]

  type decimal = { precision: int option; scale: int option } [@@deriving eq, show{with_path=false}, json, jsonschema]

  type row_field = { source_parameter : string; column : string }
    [@@deriving eq, ord, show{with_path=false}, json, jsonschema]

  type nullability =
  | Nullable (** can be NULL *)
  | Strict (** cannot be NULL *)
  | Depends (** unknown, to be determined *)
  | Nullable_as of row_field list
  [@@deriving eq, show{with_path=false}, json, jsonschema] [@@compact_variants]

  (* The type constructors, shared by ground types and signature templates. *)
  module Compound = struct
    type 'a t = Array of 'a | Map of 'a * 'a | Tuple of 'a list | Fun of 'a list * 'a
    [@@deriving eq, iter, map, fold, json, jsonschema] [@@compact_variants]

    let show show_item =
      let show_items items = String.concat ", " (List.map show_item items) in
      function
      | Array element -> sprintf "Array(%s)" (show_item element)
      | Map (key, value) -> sprintf "Map(%s, %s)" (show_item key) (show_item value)
      | Tuple elements -> sprintf "Tuple(%s)" (show_items elements)
      | Fun (args, ret) -> sprintf "(%s) -> %s" (show_items args) (show_item ret)

    let pp pp_item pf compound =
      Format.pp_print_string pf (show (Format.asprintf "%a" pp_item) compound)

    let zip pair left right =
      match left, right with
      | Array a, Array b -> Some (Array (pair a b))
      | Map (ka, va), Map (kb, vb) -> Some (Map (pair ka kb, pair va vb))
      | Tuple a, Tuple b when List.compare_lengths a b = 0 ->
        Some (Tuple (List.map2 pair a b))
      | Fun (aa, ra), Fun (ab, rb) when List.compare_lengths aa ab = 0 ->
        Some (Fun (List.map2 pair aa ab, pair ra rb))
      | (Array _ | Map _ | Tuple _ | Fun _), _ -> None

    let traverse visit =
      let rec many = function
        | [] -> Ok []
        | x :: xs ->
          Result.bind (visit x) (fun x -> Result.map (List.cons x) (many xs))
      in
      function
      | Array x -> Result.map (fun x -> Array x) (visit x)
      | Map (k, v) ->
        Result.bind (visit k) (fun k -> Result.map (fun v -> Map (k, v)) (visit v))
      | Tuple xs -> Result.map (fun xs -> Tuple xs) (many xs)
      | Fun (xs, r) ->
        Result.bind (many xs) (fun xs -> Result.map (fun r -> Fun (xs, r)) (visit r))
  end

  (* Ground types carry nullability independently at every recursive node. *)
  type kind =
    | Int
    | UInt64
    | Text
    | Blob
    | Float
    | Bool
    | Datetime
    | Decimal of decimal
    | Union of union
    | StringLiteral of string
    | FloatingLiteral of float
    | Json_path
    | One_or_all
    | Json
    | Any (* FIXME - Top and Bottom ? *)
    | Row_field of row_field
    | Compound of t Compound.t
    [@@compact_variants]
    (* TODO NULL is currently typed as Any? which actually is a misnormer *)
  and t = { t : kind; nullability : nullability; }[@@deriving eq, show{with_path=false}, json, jsonschema]

  let compound_of_kind = function
    | Compound compound -> Some compound
    | Int | UInt64 | Text | Blob | Float | Bool | Datetime | Decimal _ | Union _
    | StringLiteral _ | FloatingLiteral _ | Json_path | One_or_all | Json | Any | Row_field _ -> None

  let matching_compounds x y =
    match compound_of_kind x, compound_of_kind y with
    | Some left, Some right -> Compound.zip (fun left right -> left, right) left right
    | None, _ | _, None -> None

    let rec show_kind = function
      | Union { ctors; _ } -> sprintf "Union (%s)" (String.concat "| " (Enum_kind.Ctors.elements ctors))
      | StringLiteral l -> sprintf "StringLiteral (%s)" l
      | FloatingLiteral f -> sprintf "FloatingLiteral (%g)" f
      | Decimal { precision = Some p; scale = Some s } -> sprintf "Decimal(%d,%d)" p s
      | Decimal { precision = Some p; scale = None } -> sprintf "Decimal(%d)" p
      | Decimal _ -> "Decimal"
      | Row_field { source_parameter; column } -> sprintf "@%s.%s" source_parameter column
      | Compound compound -> Compound.show show compound
      | (Int | UInt64 | Text | Blob | Float | Bool | Datetime | Json_path | One_or_all | Json | Any) as kind ->
        Format.asprintf "%a" pp_kind kind
    and show { t; nullability; } =
      show_kind t ^ (match nullability with Nullable -> "?" | Depends -> "??" | Strict -> "" | Nullable_as _ -> "?@")

  let nullability nullability = fun t -> { t; nullability }
  let strict = nullability Strict
  let depends = nullability Depends
  let nullable = nullability Nullable
  let make_nullable { t; nullability=_ } = nullable t

  let make_strict { t; nullability=_ } = strict t

  let make_enum_kind ctors = Union { ctors = (Enum_kind.make ctors); is_closed = true }

  let is_strict { nullability; _ } = nullability = Strict

  let is_nullable { nullability; _ } = nullability = Nullable

  let (=) : t -> t -> bool = equal

  let _ = pp
  let pp pf t = Format.pp_print_string pf (show t)

  let type_name t = show_kind t.t

  let is_any { t; nullability = _ } = equal_kind t Any

  let is_one_or_all s = List.mem (String.lowercase_ascii s) ["one"; "all"]

  let check_exact_exact_number value { precision; scale } =
  match precision, scale with
  | Some p, Some s ->
      let max =
        (10. ** float_of_int (p - s)) -. (10. ** (-. float_of_int s))
      in
      value >= -.max && value <= max
  | _ -> true

  let nullable_as columns = Nullable_as (List.sort_uniq compare_row_field columns)

  let either_nullable x y =
    match x, y with
    | _, Nullable
    | Nullable, _ -> Nullable
    | Nullable_as a, Nullable_as b -> nullable_as (a @ b)
    | (Nullable_as _ as n), (Strict | Depends)
    | (Strict | Depends), (Nullable_as _ as n) -> n
    | _, Strict
    | Strict, _ -> Strict
    | Depends, Depends -> Depends

  (** @return (subtype, supertype) *)
  let rec order_kind x y =
    match x, y with
    | x, y when equal_kind x y -> `Equal
    | StringLiteral a, StringLiteral b ->
      `StringLiteralUnion (Union { ctors = (Enum_kind.make [a; b]); is_closed = false })

    | StringLiteral a, Union u | Union u, StringLiteral a ->
      let b = u.ctors in
      let b' = Enum_kind.Ctors.add a b in
      begin match Enum_kind.Ctors.mem a b, u.is_closed with
      | true, true -> `Order (Union u, Union u)
      | true, false -> `Order (StringLiteral a, Union { u with ctors = b' })
      | false, false -> `StringLiteralUnion (Union { ctors = b'; is_closed = false })
      | false, true -> `No
      end
    | StringLiteral _  as x , Text -> `Order (x, Text)
    | Text, (StringLiteral _ as x) -> `Order (x, Text)

    (* TODO enums are compared structurally, which is MySQL. In PostgreSQL they are nominal. *)
    | Text, (Union _ as x) | (Union _ as x), Text -> `Order (x, Text)
    | (Union u1 as x1), (Union u2 as x2) when Enum_kind.Ctors.equal u1.ctors u2.ctors ->
      if u1.is_closed then `Order (x1, x2) else `Order (x2, x1)
    | Union { ctors = a; _ } as x1, (Union { ctors = b ;_ } as x2)  when Enum_kind.Ctors.subset b a -> `Order (x2, x1)

    | StringLiteral x, Datetime | Datetime, StringLiteral x -> `Order (Datetime, StringLiteral x)
    | StringLiteral x, Blob | Blob, StringLiteral x -> `Order (Blob, StringLiteral x)
    | Any, t | t, Any -> `Order (t, t)

    | Int, Decimal dec | Decimal dec, Int -> `Order (Int, Decimal dec)
    | Decimal d1, Decimal d2 when not (equal_decimal d1 d2) ->
        let scale = match d1.scale, d2.scale with
          | None, _ | _, None -> None
          | Some a, Some b -> Some (max a b) in
        let common = Decimal { precision = None; scale } in
        `Order (common, common)
    | FloatingLiteral _, FloatingLiteral _ -> `Order (Float, Float)
    | Int, Float | Float, Int -> `Order (Int, Float)
    | Decimal _, Float | Float, Decimal _ -> `No
    | FloatingLiteral _, Int | Int, FloatingLiteral _ -> `Order (Int, Float)
    | FloatingLiteral x, Float | Float, FloatingLiteral x -> `Order (FloatingLiteral x, Float)
    | FloatingLiteral f, Decimal dec | Decimal dec, FloatingLiteral f ->
        if check_exact_exact_number f dec then `Order (Decimal dec, Decimal dec) else `No
    (* UInt64 cannot be a subtype of Float: double precision only guarantees exact
     representation up to 2^53 (~9e15), but UInt64 can hold values up to 2^64-1 (~18e18).
     Converting large UInt64 values to Float would lose precision *)
    | UInt64, Int | Int, UInt64 -> `Order (Int, UInt64)
    | Text, Blob | Blob, Text -> `Order (Text, Blob)
    | Int, Datetime | Datetime, Int -> `Order (Int, Datetime)
    | Text, Datetime | Datetime, Text -> `Order (Datetime, Text)

    (*  JSON literal validation:
       sqlgg can statically validate JSON string literals at compile time:

       Valid JSON literals are accepted:
       '{"valid": "example"}' -> StringLiteral is subtype of Json
       '["array", "example"]' -> StringLiteral is subtype of Json
       '"simple string"'      -> StringLiteral is subtype of Json

       Invalid JSON literals are rejected:
       '{NOTVALID|}' -> No subtype relation, compile error
       '{missing: quotes}' -> No subtype relation, compile error

       However, sqlgg cannot validate JSON strings constructed dynamically:
       CONCAT('{"key": "', user_input, '"}') -> Text type, no validation
       CONCAT('{"key": "', column_name, '"}') -> Text type, no validation (column value unknown)
       JSON_EXTRACT(dynamic_column, '$.path') -> Json type, runtime validation

       This static validation helps catch JSON syntax errors early in development
       while still allowing dynamic JSON construction when needed.
    *)

    | Json, StringLiteral x | StringLiteral x, Json ->
      begin match Yojson.Safe.from_string x with
        | _ -> `Order (StringLiteral x, Json)
        | exception Yojson.Json_error _ -> `No
      end
    | Text, Json | Json, Text -> `Order (Json, Text)
    | Blob, Json | Json, Blob -> `Order (Json, Blob)

    | (Json_path, StringLiteral x | StringLiteral x, Json_path)
        when Sqlgg_json_path.Json_path.is_valid x -> `Order (StringLiteral x, Json_path)
    | Json_path, Text | Text, Json_path -> `Order (Json_path, Text)

    | (One_or_all, StringLiteral x | StringLiteral x, One_or_all) when is_one_or_all x -> `Order (StringLiteral x, One_or_all)
    | Json, One_or_all | One_or_all, Json -> `Order (One_or_all, Text)

    | _ ->
      let order_component (left, right) =
        let nullability = either_nullable left.nullability right.nullability in
        let ordered (sub, super) = Ok ({ t = sub; nullability }, { t = super; nullability }) in
        match order_kind left.t right.t with
        | `No -> Error ()
        | `Equal -> ordered (left.t, left.t)
        | `Order pair -> ordered pair
        | `StringLiteralUnion typ -> ordered (typ, typ)
      in
      match Option.map (Compound.traverse order_component) (matching_compounds x y) with
      | Some (Ok ordered) ->
        `Order (Compound (Compound.map fst ordered), Compound (Compound.map snd ordered))
      | Some (Error ()) | None -> `No

  let nullable_as_fields { nullability; t = _ } =
    match nullability with
    | Nullable_as fields -> fields
    | Nullable | Strict | Depends -> []

  let row_field_of_kind = function
    | Row_field field -> Some field
    | Int | UInt64 | Text | Blob | Float | Bool | Datetime | Decimal _ | Union _ | StringLiteral _
    | FloatingLiteral _ | Json_path | One_or_all | Json | Any | Compound _ -> None

  let common_nullability = List.fold_left (fun acc t -> either_nullable acc t.nullability) Depends

  let common_nullability l = match common_nullability l with Depends -> Strict | n -> n
  let undepend t nullability = if equal_nullability t.nullability Depends then { t with nullability } else t

  let scoped_nullability scope typ nullability =
    match scope, compound_of_kind typ.t with
    | Sql_semantics.Nullable_scope.Scalar_types, Some _ -> Strict
    | Sql_semantics.Nullable_scope.Any_type, _
    | Sql_semantics.Nullable_scope.Scalar_types, None -> nullability

  let common_type_ select x y =
    let kind =
      match order_kind x.t y.t with
      | `No -> None
      | `Equal -> Some x.t
      | `Order pair -> Some (select pair)
      | `StringLiteralUnion t -> Some t
    in
    Option.map (fun t -> { t; nullability = either_nullable x.nullability y.nullability }) kind

  let common_type_l_ order = function
  | [] -> None
  | t::ts -> List.fold_left (fun acc t -> match acc with None -> None | Some prev -> common_type_ order prev t) (Some t) ts

  let subtype = common_type_ fst
  let supertype = common_type_ snd

  let common_bound select types =
    match common_type_l_ select types with
    | Some { t = FloatingLiteral _; nullability } -> Some { t = Float; nullability }
    | result -> result

  let common_subtype types = common_bound fst types
  let common_supertype types = common_bound snd types

  let common_type = subtype

  let uninstantiated_row_field { source_parameter; column } =
    fail "source parameter @%s is not instantiated, column %s has no type" source_parameter column

  (* Signature templates add variables to the ground type language. *)
  type tyvar =
    | Typ of t
    | Var of int
    | Compound_of of tyvar Compound.t
    [@@deriving show{with_path=false}, eq, json, jsonschema] [@@compact_variants]

  let rec string_of_tyvar = function
    | Typ t -> show t
    | Var i -> sprintf "'%c" (Char.chr @@ Char.code 'a' + i)
    | Compound_of compound -> Compound.show string_of_tyvar compound

  module Template : sig
    type substitution
    type mismatch =
      | Constructor_mismatch of { template : tyvar; actual : t }
      | Variable_mismatch of { variable : int; previous : t; actual : t }
      | Unbound_variable of int

    val empty : substitution
    val bind_all : substitution -> (tyvar * t) list -> (substitution, mismatch) result
    val instantiate : substitution -> tyvar -> (t, mismatch) result
    val refine : substitution -> tyvar -> t -> (t, mismatch) result
  end = struct
    type substitution = (int * t) list

    type mismatch =
      | Constructor_mismatch of { template : tyvar; actual : t }
      | Variable_mismatch of { variable : int; previous : t; actual : t }
      | Unbound_variable of int

    let empty = []

    (* An unknown compound contributes unknown variables, but cannot constrain fixed leaves. *)
    let align template expected = function
      | None | Some { t = Any; _ } ->
        Ok (Depends, Compound.map (fun child -> child, None) expected)
      | Some actual ->
        let zip = Compound.zip (fun child typ -> child, Some typ) expected in
        match Stdlib.Option.bind (compound_of_kind actual.t) zip with
        | Some children -> Ok (actual.nullability, children)
        | None -> Error (Constructor_mismatch { template; actual })

    let resolve_fixed template expected = function
      | None -> Ok expected
      | Some actual ->
        Stdlib.Option.to_result ~none:(Constructor_mismatch { template; actual })
          (common_type expected actual)

    let rec bind substitution (template, actual) =
      match template with
      | Typ expected -> Result.map (fun _ -> substitution) (resolve_fixed template expected actual)
      | Var variable ->
        let actual = Option.default (depends Any) actual in
        begin match List.assoc_opt variable substitution with
        | None -> Ok ((variable, actual) :: substitution)
        | Some previous ->
          begin match common_type previous actual with
          | Some common ->
            Ok ((variable, common) :: List.remove_assoc variable substitution)
          | None -> Error (Variable_mismatch { variable; previous; actual })
          end
        end
      | Compound_of expected ->
        Result.bind (align template expected actual) (fun (_, children) ->
          Compound.fold (fun state child -> Result.bind state (fun subst -> bind subst child))
            (Ok substitution) children)

    let bind_all substitution arguments =
      List.fold_left (fun bound (template, actual) ->
        Result.bind bound (fun substitution -> bind substitution (template, Some actual)))
        (Ok substitution) arguments

    let rec resolve substitution template actual =
      match template with
      | Typ expected -> resolve_fixed template expected actual
      | Var variable ->
        Stdlib.Option.to_result ~none:(Unbound_variable variable) (List.assoc_opt variable substitution)
      | Compound_of expected ->
        Result.bind (align template expected actual) (fun (nullability, children) ->
          Result.map (fun refined -> { t = Compound refined; nullability })
            (Compound.traverse (fun (child, actual) -> resolve substitution child actual) children))

    let instantiate substitution template = resolve substitution template None
    let refine substitution template actual = resolve substitution template (Some actual)
  end
end

module Constraint =
struct
  module StringSet = struct
    include String_set
    let show s = [%derive.show: string list] (elements s)
    let pp fmt s = Format.fprintf fmt "%s" (show s)
  end

  type conflict_algo = | Ignore | Replace | Abort | Fail | Rollback
    [@@deriving show{with_path=false}, ord, eq, json, jsonschema] [@@compact_variants]

  type composite = | CompositePrimary of StringSet.t | CompositeUnique of StringSet.t
    [@@deriving show{with_path=false}, ord, eq, json, jsonschema]

  type clickhouse_column = Materialized | Alias | Ephemeral
    [@@deriving show{with_path=false}, ord, eq, json, jsonschema]

  type t = | PrimaryKey | NotNull | Null | Unique | Autoincrement | OnConflict of conflict_algo | WithDefault | Composite of composite
    | Clickhouse_column of clickhouse_column
    [@@deriving show{with_path=false}, ord, eq, json, jsonschema] [@@compact_variants]

  let make_composite_primary cols = Composite (CompositePrimary (StringSet.of_list cols))
  let make_composite_unique cols = Composite (CompositeUnique (StringSet.of_list cols))
end

module Constraints = struct
  include Set.Make(Constraint)
  let show s = [%derive.show: Constraint.t list] (elements s)
  let pp fmt s = Format.fprintf fmt "%s" (show s)
  let to_json s = [%to_json: Constraint.t list] (elements s)
  let of_json j = of_list ([%of_json: Constraint.t list] j)
  let t_jsonschema () = list_jsonschema (Constraint.t_jsonschema ())
end

module Meta = struct

  type t = string String_map.t [@@deriving json, jsonschema]

  let of_list list = List.fold_left (fun map (k, v) -> String_map.add k v map) String_map.empty list

  let empty () = String_map.empty
  let is_empty = String_map.is_empty
  let find_opt map key = String_map.find_opt key map

  let pp fmt t =
    Format.fprintf fmt "{%s}"
      (String.concat "; " (List.map (fun (k, v) -> sprintf "%s = %s" k v) (String_map.bindings t)))

  let equal = String_map.equal String.equal

  let merge_right a b = String_map.union (fun _ _ v -> Some v) a b

  let inter a b = String_map.filter (fun k v -> Option.map_default (String.equal v) false (find_opt b k)) a

  let common x y =
    match x, y with
    | None, m | m, None -> m
    | Some a, Some b -> Some (inter a b)

  let common_all = List.fold_left common None
  let of_option = Option.default (empty ())
  let declared m = if is_empty m then None else Some m
  let shared metas = of_option (common_all (List.map declared metas))
  let internal_keys = [ "non_nullifiable"; "json_null_kind"; "text_as_json" ]

  let of_domain m = List.fold_left (fun m k -> String_map.remove k m) m internal_keys

  let get_is_non_nullifiable meta = String.equal (Option.default "false" (find_opt meta "non_nullifiable")) "true"
end

type attr = {name : string; domain : Type.t; extra : Constraints.t; meta: Meta.t; }
  [@@deriving eq, show {with_path=false}, json, jsonschema]

(**
  Determines whether JSON null is allowed as a valid value in the column.

  JSON null (i.e. the literal `null` in a JSON document) is distinct from SQL NULL.
  - JSON null is an actual value in JSON and can appear inside arrays or objects.
  - SQL NULL means "no value at all" and causes most JSON functions to return NULL
    if encountered as an argument (e.g. JSON_ARRAY_APPEND returns NULL if any argument is SQL NULL).

  Standard SQL DDL (e.g. CREATE TABLE) does not allow expressing whether JSON null is allowed
  for JSON columns — it only covers SQL NULL via NOT NULL constraints.

  To bridge this semantic gap, we introduce a custom meta-attribute `json_null_kind`:
    - "true" or "auto" → JSON null is allowed (treated as a Nullable domain)
    - "false"          → JSON null is disallowed (treated as Strict)

  Additionally, if `text_as_json` is set and the underlying type is `Text`,
  we apply the same logic (since JSON is serialized into text in that case).

  The resulting domain is:
    - Nullable → JSON null is allowed in values
    - Strict   → JSON null is rejected during validation

  This impacts how JSON expressions are parsed, validated, and how DDL is generated.
*)
let value_domain attr =
  match Meta.find_opt attr.meta "json_null_kind", Meta.find_opt attr.meta "text_as_json", attr.domain with
  | v, _, ({ t = Json; nullability } as d)
  | v, Some "true", ({ t = Text; nullability } as d) ->
    let nullability = match v, nullability with
    | Some "false", Type.Strict -> Type.Strict
    | _ -> Type.Nullable
    in
    { Type.t = d.t; nullability; }
  | _, Some _, _ ->
    fail "Column %s has text_as_json meta, but its type is not Text" attr.name
  | Some _, _, _ ->
    fail "Column %s has json_null_kind meta, but its type is not Json or Text" attr.name
  | None, _, _ ->
    attr.domain

let unique_keys schema =
  let keys_of a =
    Constraints.fold (fun c acc ->
      match c with
      | Constraint.PrimaryKey | Unique -> Constraint.StringSet.singleton a.name :: acc
      | Composite (CompositePrimary s | CompositeUnique s) -> s :: acc
      | NotNull | Null | Autoincrement | OnConflict _ | WithDefault | Clickhouse_column _ -> acc)
      a.extra []
  in
  List.concat_map keys_of schema |> List.sort_uniq Constraint.StringSet.compare

let make_attribute name kind extra ~meta =
  if Constraints.mem Null extra && Constraints.mem NotNull extra then fail "Column %s can be either NULL or NOT NULL, but not both" name;
  let domain = Type.{ t = Option.default Int kind; nullability = if List.exists (fun cstrt -> Constraints.mem cstrt extra) [NotNull; PrimaryKey]
    then Strict else Nullable } in
  {name;domain;extra;meta=Meta.of_list meta;}

let unnamed_attribute ?(meta = Meta.empty()) domain = {name="";domain;extra=Constraints.empty;meta;}

let make_attribute' ?(extra = Constraints.empty) ?(meta = []) name domain = { name; domain; extra; meta = Meta.of_list meta; }

module Schema =
struct
  type t = attr list
    [@@deriving show, eq, json, jsonschema]

  exception Error of t * string

  module Source = struct
    module Attr = struct
      type 'a t = { attr: attr; sources: 'a list } [@@deriving show]

      let by_name name sattr = sattr.attr.name = name

      let map_attr f sattr = { sattr with attr = f sattr.attr }
    end

    type 'a t = 'a Attr.t list

    let to_schema list = List.map (fun sattr -> sattr.Attr.attr) list

    let of_schema ?(sources = []) list = List.map (fun attr -> { Attr.attr; sources }) list

    let find_by_name t name = List.find_all (Attr.by_name name) t

    let find t name =
      match find_by_name t name with
      | [x] -> x
      | [] -> raise (Error (to_schema t, "missing attribute : " ^ name))
      | _ -> raise (Error (to_schema t, "duplicate attribute : " ^ name))

    let mem_by_name t a =
      match find_by_name t a.Attr.attr.name with
      | [_] -> true
      | [] -> false
      | _ -> raise (Error (to_schema t, "duplicate attribute : " ^ a.attr.name))

    let sub_by_name l del = List.filter (fun x -> not (mem_by_name del x)) l
  end

  let raise_error t fmt = Printf.ksprintf (fun s -> raise (Error (t,s))) fmt

  (** FIXME attribute case sensitivity? *)
  let by_name name = function attr -> attr.name = name
  let find_by_name t name = List.find_all (by_name name) t

  let find t name =
    match find_by_name t name with
    | [x] -> x
    | [] -> raise (Error (t,"missing attribute : " ^ name))
    | _ -> raise (Error (t,"duplicate attribute : " ^ name))

  let make_unique = List.unique ~cmp:(fun a1 a2 -> a1.name = a2.name && a1.name <> "")
  let is_unique t = List.length (make_unique t) = List.length t
  let check_unique t = is_unique t || raise (Error (t,"duplicate attributes"))

  let project names t = List.map (find t) names

  let change_inplace t before after =
    ignore (find t before);
    List.map (fun attr ->
      match by_name before attr with
      | true -> after
      | false -> attr ) t

  let exists t name =
    match (find t name : attr) with
    | _ -> true
    | exception _ -> false

  let rename t oldname newname =
    if not (exists t oldname) then raise @@ Error (t, "no such column : " ^ oldname);
    if exists t newname then raise @@ Error (t, "column already exists : " ^ newname);
    List.map (fun attr -> if attr.name = oldname then { attr with name = newname } else attr) t

  let to_string v = v |> List.map (fun attr -> sprintf "%s %s" (Type.show attr.domain) attr.name) |>
    String.concat ", " |> sprintf "[%s]"
  let names t = t |> List.map (fun attr -> attr.name) |> String.concat "," |> sprintf "[%s]"

  module Join = struct

    type 'a condition = On of 'a | Default | Natural | Using of string list [@@deriving show, eq, json, jsonschema] [@@compact_variants]
    type typ = Left | Right | Full | Inner | Straight [@@deriving show, eq, json, jsonschema] [@@compact_variants]

    let cross t1 t2 = t1 @ t2

    let common_columns cond t1 t2 =
      let with_counterpart a = a, Source.find t2 a.Source.Attr.attr.name in
      match cond with
      | Natural -> t1 |> List.filter (Source.mem_by_name t2) |> List.map with_counterpart
      | Using l -> List.map (fun name -> with_counterpart (Source.find t1 name)) l
      | On _ | Default -> []

    (* TODO check that attribute types match (ignoring nullability)? *)
    let natural t1 t2 =
      let common = List.map fst (common_columns Natural t1 t2) in
      let t1only = Source.sub_by_name t1 common in
      begin match common with
      | _ :: _ -> ()
      | [] ->
        raise (Error (Source.to_schema t1, "no common attributes for natural join of " ^
          names (Source.to_schema t1) ^ " and " ^ names (Source.to_schema t2)))
      end;
      common @ t1only @ Source.sub_by_name t2 common

    let using l t1 t2 =
      let common = List.map fst (common_columns (Using l) t1 t2) in
      common @ Source.sub_by_name t1 common @ Source.sub_by_name t2 common

    let join ~outer_join_padding ~nullable_scope typ cond a b =
      let padded schema =
        match outer_join_padding with
        | Sql_semantics.Outer_join_padding.Type_default -> schema
        | Sql_semantics.Outer_join_padding.Null ->
          List.map (fun ({ Source.Attr.attr; _ } as source) ->
            match Type.scoped_nullability nullable_scope attr.domain Nullable with
            | Strict -> source
            | Nullable | Depends | Nullable_as _ ->
              { source with attr = { attr with domain = Type.make_nullable attr.domain;
                extra = Constraints.remove Constraint.NotNull attr.extra } }) schema
      in
      let action = match cond with Default | On _ -> cross | Natural -> natural | Using l -> using l in
      match typ with
      | Inner | Straight -> action a b
      | Left -> action a (padded b)
      | Right -> action (padded a) b
      | Full -> action (padded a) (padded b)

  end

  let cross_all l = List.fold_left Join.cross [] l

  let compound ?(supertype = Type.supertype) t1 t2 =
    let open Source in
    let open Attr in
    if List.compare_lengths t1 t2 <> 0 then
      raise (Error (to_schema t1, to_string (to_schema t1)
          ^ " differs in size to " ^ to_string (to_schema t2)));
    let show_name i a =
      match a.name with
      | "" -> sprintf "column %d (of %d)" (i+1) (List.length t1)
      | s -> s
    in
    List.combine t1 t2
    |> List.mapi begin fun i (a1,a2) ->
      match supertype a1.attr.domain a2.attr.domain with
      | Some t ->
        let meta = Meta.shared [ a1.attr.meta; a2.attr.meta ] in
        Attr.map_attr (fun attr -> { attr with domain = t; meta }) a1
      | None -> raise (Error (to_schema t1, sprintf "Attributes do not match : %s of type %s and %s of type %s"
        (show_name i a1.attr) (Type.show a1.attr.domain)
        (show_name i a2.attr) (Type.show a2.attr.domain)))
    end

  let add t col pos =
    match find_by_name t col.name with
    | [] ->
      begin
      match pos with
      | `First -> col::t
      | `Default -> t @ [col]
      | `After name ->
        try
          let (i,_) = List.findi (fun _ attr -> by_name name attr) t in
          let (l1,l2) = List.split_nth (i+1) t in
          l1 @ (col :: l2)
        with
          Not_found -> raise (Error (t,"Can't insert column " ^ col.name ^ " after non-existing column " ^ name))
      end
    | _ -> raise (Error (t,"Already has column " ^ col.name))

  let drop t col =
    ignore (find t col);
    List.remove_if (by_name col) t

  let change t oldcol col pos =
    match pos with
    | `Default -> change_inplace t oldcol col
    | `First | `After _ -> add (drop t oldcol) col pos

  let to_string = show
  let print x = prerr_endline (to_string x)

end

type table_name = { db : string option; tn : string [@main] }
  [@@deriving make, eq, ord, show, json, jsonschema]
let show_table_name { db; tn } = match db with Some db -> sprintf "%s.%s" db tn | None -> tn
type schema = Schema.t [@@deriving show, eq, json, jsonschema]
type table = table_name * schema [@@deriving show]
type table_alias = {
  alias : table_name located;
  target : table_name option;
} [@@deriving show]

type join_source = { table : table_name; alias : table_name option } [@@deriving show, eq, json, jsonschema]
let join_source_name { table; alias } = Option.default table alias

let print_table out (name,schema) =
  IO.write_line out (show_table_name name);
  schema |> List.iter begin fun {name;domain;extra;_} ->
    IO.printf out "%10s %s %s\n" (Type.show domain) name (Constraints.show extra)
  end;
  IO.write_line out ""

(** optional name and start/end position in string *)
type param_id = string option located [@@deriving show, eq, json, jsonschema]
type shared_query_ref_id = string located [@@deriving show, eq, json, jsonschema]

type int_size = Tiny | Small | Medium | Big
  [@@deriving show {with_path=false}, eq, json, jsonschema] [@@compact_variants]

type lob_size = Tiny | Medium | Long
  [@@deriving show {with_path=false}, eq, json, jsonschema] [@@compact_variants]

type signedness = Signed | Unsigned
  [@@deriving show {with_path=false}, eq, json, jsonschema] [@@compact_variants]

type float_precision = Single | Double
  [@@deriving show {with_path=false}, eq, json, jsonschema] [@@compact_variants]

module Source_type = struct
  type text_flavor =
    | PlainText of lob_size option
    | Char of int option
    | Varchar of int option
    | Varchar2 of int option
    [@@deriving show, eq, json, jsonschema]

  type blob_flavor =
    | PlainBlob of lob_size option
    | Varbinary of int option
    [@@deriving show, eq, json, jsonschema]

  type kind = Infer of Type.kind
    | Int of { size : int_size option; sign : signedness; display_width : int option }
    | Float of float_precision
    | Blob of blob_flavor
    | Text of text_flavor
    [@@deriving show, eq, json, jsonschema]

  type t = { t : kind; nullability : Type.nullability; } [@@deriving eq, show{with_path=false}, make, json, jsonschema]

  let nullability nullability t = { t = Infer t; nullability }
  let strict = nullability Type.Strict
  let depends = nullability Type.Depends
  let nullable = nullability Type.Nullable

  let kind_to_type_kind = function
    | Infer ty -> ty
    | Int { size = Some Big; sign = Unsigned; _ } -> Type.UInt64
    | Int _ -> Type.Int
    | Float _ -> Type.Float
    | Blob _ -> Type.Blob
    | Text _ -> Type.Text

  let to_infer_type { t; nullability; } = { Type.t = kind_to_type_kind t; nullability }

end

type 't param = { id : param_id; typ : 't; } [@@deriving show, make, map, eq, json, jsonschema]
type option_actions_kind = BoolChoices | SetDefault [@@deriving show, eq, json, jsonschema] [@@compact_variants]
type params = Type.t param list [@@deriving show]
type in_or_not_in = [`In | `NotIn] [@@deriving show, eq, json, jsonschema] [@@compact_variants]
type 'expr choice = { ctor : param_id; ctor_pos : Pos.t; body : 'expr option } [@@deriving show, eq, json, jsonschema]
type 'expr choices = 'expr choice list [@@deriving show, eq, json, jsonschema]

type ctor =
| Simple of var list choice
| Verbatim of string * string
and var =
| Single of Type.t param * Meta.t
| SingleIn of Type.t param * Meta.t
| ChoiceIn of { param: param_id; kind : in_or_not_in; vars: var list }
| Choice of param_id * ctor list
| DynamicSelect of param_id * ctor list
| DynamicSelectJoin of { pid : param_id; pos : Pos.t; source : join_source }
| TupleList of param_id * tuple_list_kind
(* It differs from Choice that in this case we should generate sql "TRUE", it doesn't seem reusable *)
| OptionActionChoice of param_id * var list * (Pos.t * Pos.t) * option_actions_kind
| SharedVarsGroup of vars * shared_query_ref_id
| SourceParameter of string located
and tuple_list_kind =
  | Insertion of schema
  | Where_in of ((Type.t * Meta.t) list * in_or_not_in) located
  | ValueRows of { types: Type.t list; values_start_pos: int; }
and vars = var list
[@@deriving show, eq, json, jsonschema]

let ctor_vars = function
  | Simple { body; _ } -> Stdlib.Option.value ~default:[] body
  | Verbatim _ -> []

let sub_vars = function
  | Single _ | SingleIn _ | TupleList _ | DynamicSelectJoin _ | SourceParameter _ -> []
  | ChoiceIn { vars; _ } -> vars
  | OptionActionChoice (_, vars, _, _) -> vars
  | SharedVarsGroup (vars, _) -> vars
  | Choice (_, ctors) | DynamicSelect (_, ctors) -> List.concat_map ctor_vars ctors

let rec all_vars vars = List.concat_map (fun v -> v :: all_vars (sub_vars v)) vars

let source_parameter_occurrences vars =
  List.filter_map (function
    | SourceParameter name -> Some name
    | Single _ | SingleIn _ | ChoiceIn _ | Choice _ | DynamicSelect _ | DynamicSelectJoin _ | TupleList _
    | OptionActionChoice _ | SharedVarsGroup _ -> None)
    (all_vars vars)

let map_sub_vars f =
  let map_ctor = function
    | Simple c -> Simple { c with body = Option.map f c.body }
    | Verbatim _ as c -> c
  in
  function
  | Single _ | SingleIn _ | TupleList _ | DynamicSelectJoin _ | SourceParameter _ as v -> v
  | ChoiceIn t -> ChoiceIn { t with vars = f t.vars }
  | OptionActionChoice (p, vars, pos, kind) -> OptionActionChoice (p, f vars, pos, kind)
  | SharedVarsGroup (vars, id) -> SharedVarsGroup (f vars, id)
  | Choice (p, ctors) -> Choice (p, List.map map_ctor ctors)
  | DynamicSelect (p, ctors) -> DynamicSelect (p, List.map map_ctor ctors)

let var_pos = function
  | Single (p, _) | SingleIn (p, _) -> fst p.id.pos
  | Choice (id, _) | DynamicSelect (id, _) | TupleList (id, _)
  | OptionActionChoice (id, _, _, _) -> fst id.pos
  | ChoiceIn { param; _ } -> fst param.pos
  | SharedVarsGroup (_, id) -> fst id.pos
  | SourceParameter name -> fst name.pos
  | DynamicSelectJoin { pos = (j1, _); _ } -> j1

type alter_pos = [ `After of string | `Default | `First ] [@@deriving show {with_path=false}, eq, json, jsonschema] [@@compact_variants]

type direction = [ `Fixed | `Param of param_id ] [@@deriving show, eq, json, jsonschema] [@@compact_variants]

type cte_supported_compound_op = [ `Union | `Union_all ] [@@deriving show, eq, json, jsonschema] [@@compact_variants]

type compound_op = [ cte_supported_compound_op | `Except | `Intersect ] [@@deriving show, eq, json, jsonschema] [@@compact_variants]

type int_or_param = [`Const of int | `Limit of Source_type.t param]
type limit_t = [ `Limit | `Offset ]
type col_name = {
  cname : string [@main]; (** column name *)
  tname : table_name option;
  cpos : Pos.t [@deriving.make.default dummy_pos];
} [@@deriving show, make, eq, json, jsonschema]
type logical_op = And | Or | Xor [@@deriving eq, show, json, jsonschema] [@@compact_variants]
type comparison_op = Comp_equal | Comp_num_cmp | Comp_text_cmp | Comp_num_eq | Not_distinct_op | Is_null | Is_not_null [@@deriving eq, show, json, jsonschema] [@@compact_variants]
type quantifier = [ `Any | `All ] [@@deriving eq, show, json, jsonschema] [@@compact_variants]
type select_expr_kind = [ `AsValue | `Exists ] [@@deriving eq, show, json, jsonschema] [@@compact_variants]
type null_handling_fn_kind = Coalesce of Type.tyvar * Type.tyvar | Null_if | If_null [@@deriving show, eq, json, jsonschema] [@@compact_variants]
type source_alias = { table_name : table_name located; column_aliases : schema option } [@@deriving show, eq, json, jsonschema]

open struct
  let jsonschema__t = Source_type.t_jsonschema ()
end

type select_row_locking_kind = For_update | For_share [@@compact_variants]
and limit = Source_type.t param list * bool
and nested = source * (source * Schema.Join.typ located * join_condition) located list
and source_kind = [ `Select of select_full | `Table of table_name | `Nested of nested | `ValueRows of row_values | `SourceParameter of param_id ]
and source = (source_kind * source_alias option) (* alias, position *)
and join_condition = expr Schema.Join.condition
and select = {
  source_pos : Pos.t option;
  columns : column list;
  from : nested option;
  array_join : array_join list;
  prewhere : expr option;
  where : expr option;
  group : expr list;
  having : expr option;
}
(* LEFT ARRAY JOIN keeps rows whose array is empty, with the element type's default value. *)
and array_join_kind = Inner_array_join | Left_array_join
and array_join = { array_join_kind : array_join_kind; array_join_items : array_join_item list; }
and array_join_item = { joined_array : expr; element_alias : string located option; }
and cte_item = { cte_name: string located; cols: schema option; stmt: cte_stmt; }
and cte_stmt = CteInline of select_complete | CteSharedQuery of shared_query_ref_id
and cte = { cte_items: cte_item list; is_recursive: bool; }
and select_complete = {
  select : select * (compound_op * select) list;
  order : order;
  limit_by : limit_by option;
  limit : limit option;
  select_row_locking: select_row_locking_kind located option;
  settings : Sql_semantics.Clickhouse_setting.t list;
    [@default []] [@drop_default_if_json_equal]
}
and limit_by = { per_group : limit; by : expr list; }
and select_full = { select_complete: select_complete; cte: cte option; }
and row_constructor_list = RowExprList of expr list list | RowParam of { id : param_id; types : Source_type.t list; values_start_pos: int; }
and row_values = {
  row_constructor_list: row_constructor_list;
  row_order: order;
  row_limit: limit option;
}
and order = (expr * direction option) list
and agg_with_order_kind =
    | Group_concat
    | Json_arrayagg [@@compact_variants]
and agg_fun = Self (* self means that it returns the same type what aggregated columns have. ie: max, min, sum *)
    | Count (* count it's count function which never returns null  *)
    | Avg (* avg it's avg function that returns float *)
    | With_order of {
        with_order_kind: agg_with_order_kind;
        order: order;
      }
    | Typed of Type.tyvar * Type.tyvar list (* aggregate whose result follows a signature, ie: uniq, argMax *)
    [@@compact_variants]
and 't func =
  | Agg of agg_fun (* 'a -> 'a | 'a -> t *)
  | Null_handling of null_handling_fn_kind
  | Comparison of comparison_op
  | Quantified_comparison of { op: comparison_op; quantifier: quantifier }
  | Logical of logical_op
  | Negation
  | Arith of 't  (* 'a -> 'a -> t *)
  | Membership (* 'a -> { 'a }+ -> bool *)
  | Range  (* 'a -> 'a -> 'a -> bool *)
  | Like (* text -> text -> bool *)
  | Like_escape (* bool -> text -> bool *)
  | Element_access (* Array('a) -> int -> 'a | Map('k, 'v) -> 'k -> 'v *)
  | Ret of 't (* _ -> t *) (* TODO eliminate *)
  | F of Type.tyvar * Type.tyvar list
  | Col_assign of { ret_t: Type.tyvar; col_t: Type.tyvar; arg_t: Type.tyvar; }
  | Multi of {
    ret: Type.tyvar;
    fixed_args: Type.tyvar list;
    repeating_pattern: Type.tyvar list
  } [@@compact_variants]
  (* repeating_pattern is needed for functions with fixed initial args + optional repeating pattern
     Example: JSON_ARRAY_APPEND(json_doc, path, val[, path, val] ...)
     - return_type: what function returns
     - fixed_args: required initial arguments [json_doc, path, val]
     - repeating_pattern: list of types that repeat [path_type, val_type]
     Valid calls: f(a,b,c) or f(a,b,c,d,e) or f(a,b,c,d,e,f,g) etc. *)
and 't fun_ = { fn_name: string; kind: 't func; parameters: expr list; over: over option; fn_pos: Pos.t }
and over = { frame_has_a_row: bool }
and case_branch = { when_: expr; then_: expr }
and case = {
  case: expr option;
  branches: case_branch list;
  else_: expr option;
}
and in_tuple_list = { exprs: expr list; param_id: param_id; kind_in_tuple_list: in_or_not_in; }
and expr =
  | Value of Type.t collated (** literal value *)
  | Param of Source_type.t param * Meta.t
  | Inparam of Source_type.t param * Meta.t
  | Choices of param_id * expr choices
  | InChoice of param_id * in_or_not_in * expr
  | Fun of Source_type.t fun_
  | SelectExpr of select_full * select_expr_kind
  | Column of col_name collated
  | InTupleList of in_tuple_list located
   (* pos - full syntax pos from {, to }?, pos is only sql, that inside {}?
      to use it during the substitution and to not depend on the magic numbers there.
   *)
  | OptionActions of { choice: expr; pos: (Pos.t * Pos.t); kind: option_actions_kind }
  | Case of case located
  | Of_values of string (** VALUES(col_name) *)
  | Lambda of lambda (** [x -> e] / [(x, y) -> e], only meaningful as an argument of a higher-order function *)
and lambda = { lambda_params : string list; lambda_body : expr }
and column = column_kind located
and column_kind =
  | All
  | AllOf of table_name
  | Expr of expr located * string located option
[@@deriving show {with_path=false}, eq, json, jsonschema] [@@compact_variants]

type columns = column list [@@deriving show]

let array_join_items joins = List.concat_map (fun join -> join.array_join_items) joins

let array_join_exprs joins = List.map (fun item -> item.joined_array) (array_join_items joins)

let fn ?over fn_name kind parameters = Fun { fn_name; kind; parameters; over; fn_pos = dummy_pos }

let with_pos pos e =
  match e with
  | Fun f when Pos.equal f.fn_pos dummy_pos -> Fun { f with fn_pos = pos }
  | e -> e

let column ?collation collated = Column (make_collated ?collation ~collated ())

let comparison_signature op =
  let open Type in
  match op with
  | Is_null | Is_not_null -> Typ (strict Bool), [Var 0]
  | Not_distinct_op -> Typ (strict Bool), [Var 0; Var 0]
  | Comp_equal | Comp_num_cmp | Comp_text_cmp | Comp_num_eq -> Typ (depends Bool), [Var 0; Var 0]

let null_handling_signature nulls arity =
  let open Type in
  match nulls with
  | If_null | Null_if -> Var 0, [Var 0; Var 0]
  | Coalesce (ret, each) -> ret, List.make arity each

let agg_same_type = Type.(Var 0, [Var 0])

let multi_args ~fixed_args ~repeating_pattern arity =
  let fixed_count = List.length fixed_args in
  if arity < fixed_count then Error (`Too_few fixed_count)
  else if arity = fixed_count then Ok fixed_args
  else
    let extra = arity - fixed_count in
    match List.length repeating_pattern with
    | 0 -> Error (`Fixed_arity fixed_count)
    | length when extra mod length <> 0 -> Error (`Incomplete_pattern (fixed_count, length))
    | length -> Ok (List.concat (fixed_args :: List.init (extra / length) (fun _ -> repeating_pattern)))

let signature kind arity =
  let sign =
    match kind with
    | F (ret, args) -> Some (ret, args)
    | Comparison op | Quantified_comparison { op; _ } -> Some (comparison_signature op)
    | Null_handling nulls -> Some (null_handling_signature nulls arity)
    | Agg Self -> Some agg_same_type
    | Agg (Typed (ret, args)) -> Some (ret, args)
    | Col_assign { ret_t; col_t; arg_t } -> Some (ret_t, [col_t; arg_t])
    | Multi { ret; fixed_args; repeating_pattern } ->
      Stdlib.Result.to_option (Result.map (fun args -> ret, args) (multi_args ~fixed_args ~repeating_pattern arity))
    | Membership | Range -> Some Type.(Typ (depends Bool), List.make arity (Var 0))
    | Like -> Some Type.(Typ (depends Bool), [Typ (depends Text); Typ (depends Text)])
    | Like_escape -> Some Type.(Typ (depends Bool), [Typ (depends Bool); Typ (depends Text)])
    | Agg _ | Logical _ | Negation | Ret _ | Arith _ | Element_access -> None
  in
  match sign with
  | Some (_, args) when not (Int.equal (List.length args) arity) -> None
  | Some _ | None as sign -> sign

let source_fun_kind_to_infer = function
  | Ret t -> Ret (Source_type.to_infer_type t)
  | Arith t -> Arith (Source_type.to_infer_type t)
  | Agg (Self | Count | Avg | With_order _ | Typed _)
  | Null_handling _ | Comparison _ | Quantified_comparison _
  | Logical _ | Negation | F _
  | Membership | Range | Like | Like_escape | Element_access
  | Col_assign _ | Multi _ as fn -> fn

let expr_to_string = show_expr

let map_kind_exprs f = function
  | Agg (With_order ({ order; _ } as wo)) ->
    Agg (With_order { wo with order = List.map (fun (e, dir) -> f e, dir) order })
  | Agg (Self | Count | Avg | Typed _) | Null_handling _ | Comparison _ | Quantified_comparison _
  | Logical _ | Negation | Ret _ | F _ | Col_assign _ | Multi _
  | Arith _ | Membership | Range | Like | Like_escape | Element_access as kind -> kind

let sub_exprs = function
  | Value _ | Param _ | Inparam _ | Column _ | Of_values _ | SelectExpr _ -> []
  | Lambda { lambda_body; _ } -> [lambda_body]
  | Choices (_, l) -> List.filter_map (fun c -> c.body) l
  | InChoice (_, _, e) -> [e]
  | OptionActions { choice; _ } -> [choice]
  | Fun { kind = Agg (With_order { order; _ }); parameters; _ } -> parameters @ List.map fst order
  | Fun { parameters; _ } -> parameters
  | InTupleList { value = { exprs; _ }; _ } -> exprs
  | Case { value = { case; branches; else_ }; _ } ->
    option_list case
    @ List.concat_map (fun (b : case_branch) -> [b.when_; b.then_]) branches
    @ option_list else_

let map_sub_exprs f = function
  | Value _ | Param _ | Inparam _ | Column _ | Of_values _ | SelectExpr _ as e -> e
  | Choices (n, l) -> Choices (n, List.map (fun c -> { c with body = Option.map f c.body }) l)
  | InChoice (n, k, e) -> InChoice (n, k, f e)
  | OptionActions ({ choice; _ } as o) -> OptionActions { o with choice = f choice }
  | Lambda ({ lambda_body; _ } as l) -> Lambda { l with lambda_body = f lambda_body }
  | Fun ({ kind; parameters; _ } as fn) ->
    Fun { fn with kind = map_kind_exprs f kind; parameters = List.map f parameters }
  | InTupleList ({ value = { exprs; _ } as tl; _ } as loc) ->
    InTupleList { loc with value = { tl with exprs = List.map f exprs } }
  | Case ({ value = { case; branches; else_ }; _ } as located) ->
    let value = {
      case = Option.map f case;
      branches =
        List.map
          (fun (b : case_branch) -> { when_ = f b.when_; then_ = f b.then_ })
          branches;
      else_ = Option.map f else_;
    } in
    Case { located with value }

let rec expr_exists p e = p e || List.exists (expr_exists p) (sub_exprs e)

let make_partition_by = List.iter (function
  | Value _ -> fail "ORDER BY or PARTITION BY uses legacy position indication which is not supported, use expression."
  | _ -> ())

type assignment_expr =
  | RegularExpr of expr
  | AssignDefault
  | WithDefaultParam of expr * (Pos.t * Pos.t)
  [@@deriving show {with_path=false}, eq, json, jsonschema] [@@compact_variants]

type assignments = (col_name * assignment_expr) list [@@deriving show, eq, json, jsonschema]

type on_conflict = Do_update of assignments | Do_nothing [@@deriving show, eq, json, jsonschema] [@@compact_variants]

type conflict_clause =
  | On_duplicate of { assignments: assignments; }
  | On_conflict of { action: on_conflict; attrs: col_name list; }
  [@@deriving show, eq, json, jsonschema]

type insert_action_kind = Insert_into | Replace_into of Pos.t [@@deriving show, eq, json, jsonschema] [@@compact_variants]

type insert_action =
{
  insert_action_kind: insert_action_kind;
  target : table_name;
  action : [ `Set of assignments option
           | `Values of (string list option * assignment_expr list list option) (* column names * list of value tuples *)
           | `Param of (string list option * param_id)
           | `Select of (string list option * select_full) ];
  on_conflict_clause : conflict_clause located option;
} [@@deriving show {with_path=false}, eq, json, jsonschema]

type foreign_key = {
  fk_cols : string list;
  fk_ref_table : table_name;
  fk_ref_cols : string list;
} [@@deriving show {with_path=false}, eq, json, jsonschema]

type check_enforcement = Enforced | Not_enforced
  [@@deriving show {with_path=false}, eq, json, jsonschema] [@@compact_variants]

type index_visibility = Visible | Invisible
  [@@deriving show {with_path=false}, eq, json, jsonschema] [@@compact_variants]

type index_option =
  | Index_visibility of index_visibility
  | Index_comment of string
  [@@deriving show {with_path=false}, eq, json, jsonschema]

type table_constraints = [
  | `Check of check_enforcement located option
  | `Primary of string list * index_option located list
  | `Unique of string option * string list * index_option located list
  | `Foreign of foreign_key ] [@@deriving show {with_path=false}, eq, json, jsonschema] [@@compact_variants]

type index_kind  =
  | Regular_idx
  | Fulltext
  | Spatial
  [@@deriving show {with_path=false}, eq, json, jsonschema] [@@compact_variants]

module Alter_action_attr = struct

  type default = { expr : expr located; sql : string option }
    [@@deriving show {with_path=false}, eq, json, jsonschema]

  type constraint_ =
    | Syntax_constraint of Constraint.t
    | Default of default
    | On_update
    | Comment of string
    | Collate of string
    | Check of check_enforcement located option
    | Generated
    [@@deriving show {with_path=false}, eq, json, jsonschema]

  type t = {
    name : string located;
    kind : Source_type.kind collated located option;
    extra : constraint_ located list;
    meta: (string * string) list;
  }
  [@@deriving show {with_path=false}, eq, json, jsonschema]

  let default_sql (col : t) =
    List.find_map (fun (c : constraint_ located) ->
      match c.value with
      | Default { sql; _ } -> sql
      | Syntax_constraint _ | On_update | Comment _ | Collate _ | Check _ | Generated -> None
    ) col.extra

  let collation (col : t) =
    match col.kind with
    | Some { value = { collation = Some _ as c; _ }; _ } -> c
    | Some { value = { collation = None; _ }; _ } | None ->
      List.find_map (fun (c : constraint_ located) ->
        match c.value with
        | Collate value -> Some { value; pos = c.pos }
        | Syntax_constraint _ | Default _ | On_update | Comment _ | Check _ | Generated -> None
      ) col.extra

  let to_attr (x: t): attr = make_attribute x.name.value
    (Option.map (fun k -> Source_type.kind_to_type_kind k.value.collated) x.kind)
    (Constraints.of_list (List.filter_map (fun (c : constraint_ located) ->
      match c.value with
      | Syntax_constraint constraint_ -> Some constraint_
      | Default _ -> Some WithDefault
      | On_update | Comment _ | Collate _ | Check _ | Generated -> None
    ) x.extra))
    ~meta:x.meta

  (* All attributes were already checked for dialect and default expression when writing to Tables,
     we deliberately make the fields dummy to reconstruct
   *)
  let from_attr (attr: attr): t =
    let extra = attr.extra |> Constraints.elements |> List.map (fun c ->
      let c = match c with
      | Constraint.WithDefault -> Default {
          expr = make_located ~pos:(0,0) ~value:(Value (make_collated ~collated:(Type.depends Any) ()));
          sql = None;
        }
      | x -> Syntax_constraint x
      in
      make_located ~pos:(0,0) ~value:c
    ) in
    let kind = Some (make_located ~pos:dummy_pos ~value:(make_collated ~collated:(Source_type.Infer attr.domain.Type.t) ())) in
    let meta = String_map.bindings attr.meta in
    { name = make_located ~pos:dummy_pos ~value:attr.name; kind; extra; meta }
end

type index_op_kind =
  | Plain_idx
  | Unique_idx
  | Fulltext_idx
  | Spatial_idx
  [@@deriving show {with_path=false}, eq, json, jsonschema] [@@compact_variants]

type table_inline_index = {
  idx_kind : index_kind;
  idx_name : string option;
  idx_cols : string list;
  idx_unique : bool;
  idx_options : index_option located list;
}
[@@deriving show {with_path=false}, eq, json, jsonschema]

type add_index = {
  add_idx_name : string option;
  add_idx_kind : index_op_kind;
  add_idx_cols : string list;
  add_idx_options : index_option located list;
}
[@@deriving show {with_path=false}, eq, json, jsonschema]

type create_index_def = {
  ci_name : string;
  ci_table : table_name;
  ci_cols : string collated list;
  ci_kind : index_op_kind;
  ci_options : index_option located list;
}
[@@deriving show {with_path=false}, eq, json, jsonschema]

type create_target_schema = {
  schema: Alter_action_attr.t list;
  constraints: table_constraints list;
  indexes: table_inline_index located list;
}
[@@deriving show, eq, json, jsonschema]

type create_target =
  | Schema of create_target_schema
  | Select of select_full located
  | Like of table_name
[@@deriving show {with_path=false}, eq, json, jsonschema]

type charset_name = Named of string | Binary | Ascii | Unicode
  [@@deriving show {with_path=false}, eq, json, jsonschema] [@@compact_variants]

type ttl_option =
  [ `TtlSet of string * int * string
  | `TtlEnable of string
  | `TtlJobInterval of string ] [@@deriving show {with_path=false}, eq, json, jsonschema]

module Alter_column_pg = struct
  type t =
    | Set_type of Source_type.kind collated located
    | Set_not_null
    | Drop_not_null
    | Set_default
    | Drop_default
  [@@deriving show {with_path=false}, eq, json, jsonschema] [@@compact_variants]
end

type partition_bound =
  | Less_than of expr list
  | Less_than_maxvalue
  | In_values of expr list
  [@@deriving show {with_path=false}, eq, json, jsonschema]

type partition_definition = {
  partition_name : string;
  partition_bound : partition_bound option;
}
[@@deriving show {with_path=false}, eq, json, jsonschema]

let partition_exprs definitions =
  List.concat_map
    (fun { partition_bound; _ } ->
      match partition_bound with
      | Some (Less_than values | In_values values) -> values
      | Some Less_than_maxvalue | None -> [])
    definitions

type partition_by_method =
  | Partition_hash of expr
  | Partition_linear_hash of expr
  | Partition_key of int option * string list
  | Partition_linear_key of int option * string list
  | Partition_range_expr of expr
  | Partition_range_columns of string list
  | Partition_list_expr of expr
  | Partition_list_columns of string list
  [@@deriving show {with_path=false}, eq, json, jsonschema]

type partition_by = {
  partition_method : partition_by_method;
  partition_count : int option;
  partitions : partition_definition list;
}
[@@deriving show {with_path=false}, eq, json, jsonschema]

let partition_by_exprs { partition_method; partitions; _ } =
  let method_exprs =
    match partition_method with
    | Partition_hash expr
    | Partition_linear_hash expr
    | Partition_range_expr expr
    | Partition_list_expr expr -> [ expr ]
    | Partition_key _
    | Partition_linear_key _
    | Partition_range_columns _
    | Partition_list_columns _ -> []
  in
  method_exprs @ partition_exprs partitions

type auto_id_rebase = Rebase | Force_rebase
  [@@deriving show {with_path=false}, eq, json, jsonschema] [@@compact_variants]

type tiflash_replica_mode = Tiflash_replica | Hypo_tiflash_replica
  [@@deriving show {with_path=false}, eq, json, jsonschema] [@@compact_variants]

type tiflash_replica = {
  replica_count : int;
  location_labels : string list;
}
[@@deriving show {with_path=false}, eq, json, jsonschema]

type database_option =
  | Database_charset of charset_name
  | Database_collation of string located
  | Database_charset_and_collation of charset_name * string located
  [@@deriving show {with_path=false}, eq, json, jsonschema]

type alter_database_spec =
  | Alter_db_option of database_option
  | Alter_db_tiflash_replica of tiflash_replica
  [@@deriving show {with_path=false}, eq, json, jsonschema]

type sequence_option =
  | Seq_increment of int
  | Seq_start of int
  | Seq_minvalue of int
  | Seq_no_minvalue
  | Seq_maxvalue of int
  | Seq_no_maxvalue
  | Seq_cache of int
  | Seq_no_cache
  | Seq_cycle
  | Seq_no_cycle
  | Seq_as_type of Source_type.kind
  | Seq_comment of string
  [@@deriving show {with_path=false}, eq, json, jsonschema]

type alter_sequence_option =
  | Alter_seq_option of sequence_option
  | Alter_seq_restart of int option
  [@@deriving show {with_path=false}, eq, json, jsonschema]

type alter_action = [
    | `Add of Alter_action_attr.t * alter_pos
    | `RenameTable of table_name
    | `RenameColumn of string * string
    | `RenameIndex of string * string
    | `Drop of string
    | `Change of string * Alter_action_attr.t * alter_pos
    | `AddIndex of add_index
    | `DropIndex of string
    | `AddPrimaryKey of string list * index_option located list
    | `DropPrimaryKey
    | `AddConstraint of string option * table_constraints
    | `DropConstraint of string
    | `AlterCheck of string * check_enforcement
    | `Default_or_convert_to of (charset_name * string located option)
    | `TableCollation of string located
    | `TableComment of string
    | `TtlOptions of ttl_option list * Pos.t
    | `RemoveTtl of Pos.t
    | `Cache of Pos.t
    | `NoCache of Pos.t
    | `DropPartition of string
    | `TruncatePartition of string
    | `TruncateAllPartitions
    | `ExchangePartition of string * table_name
    | `ReorganizePartition of string * partition_definition list
    | `AddPartition of partition_definition list
    | `PartitionBy of partition_by
    | `RemovePartitioning
    | `SetTiflashReplica of tiflash_replica_mode * tiflash_replica
    | `AutoIncrement of auto_id_rebase * int
    | `AutoRandomBase of auto_id_rebase * int
    | `AutoIdCache of int
    | `ShardRowIdBits of int
    | `AlterIndexVisibility of string * index_visibility
    | `AlterColumnPG of string * Alter_column_pg.t located ] [@@deriving show {with_path=false}, eq, json, jsonschema] [@@compact_variants]

type alter_algorithm =
  | Algorithm_default [@as "default"]
  | Algorithm_instant [@as "instant"]
  | Algorithm_inplace [@as "inplace"]
  | Algorithm_copy [@as "copy"]
  [@@deriving show {with_path=false}, eq, enumerate, to_string, of_string, json, jsonschema] [@@compact_variants]

type alter_lock =
  | Lock_default [@as "default"]
  | Lock_none [@as "none"]
  | Lock_shared [@as "shared"]
  | Lock_exclusive [@as "exclusive"]
  [@@deriving show {with_path=false}, eq, enumerate, to_string, of_string, json, jsonschema] [@@compact_variants]

type alter_option =
  | Alter_algorithm of alter_algorithm
  | Alter_lock of alter_lock
  [@@deriving show {with_path=false}, eq, json, jsonschema]

type alter = {
  alter_table : table_name;
  alter_actions : alter_action list;
  alter_options : alter_option located list;
}
[@@deriving show, eq, json, jsonschema]

type create_type_target =
  | TypeEnum of string list
  [@@deriving show {with_path=false}, eq, json, jsonschema]

type stmt =
  | Create of table_name located * create_target
  | Drop of table_name
  | DropView of table_name
  | Alter of alter
  | Rename of (table_name * table_name) list
  | CreateIndex of create_index_def
  | Insert of insert_action
  | Delete of table_name * expr option
  | DeleteMulti of table_name list * nested * expr option
  | Set of (string * expr) list * stmt option
  | Update of table_name * assignments * expr option * order * Source_type.t param list (* where, order, limit *)
  | UpdateMulti of nested * assignments * expr option * order * Source_type.t param list (* where, order, limit *)
  | Select of select_full
  | CreateRoutine of table_name * Source_type.kind collated located option * (string * Source_type.kind collated located * expr option) list (* table_name represents possibly namespaced function name *)
  | CreateType of string * create_type_target
  | DropType of string * bool
  | CreateExtension of string
  | DropExtension of string list
  | CreateDatabase of string * database_option option
  | DropDatabase of string
  | AlterDatabase of string * alter_database_spec
  | Truncate of table_name
  | RecoverTable of table_name
  | CreateSequence of table_name * sequence_option list
  | AlterSequence of table_name * alter_sequence_option list
  | DropSequence of table_name list
  [@@deriving show {with_path=false}, eq, json, jsonschema]

(*
open Schema

let test = [{name="a";domain=Type.Int}; {name="b";domain=Type.Int}; {name="c";domain=Type.Text};];;

let () = print test
let () = print (project ["b";"c";"b"] test)
let () = print (project ["b";"d"] test)
let () = print (rename test "a" "new_a")
*)

type 'attr dynamic_field = {
  field_id : param_id;
  field_attr : 'attr;
  join_deps : int list;
}
[@@deriving show, eq, json, jsonschema]

type schema_column_with_sources =
  | AttrWithSources of table_name Schema.Source.Attr.t located
  | DynamicWithSources of param_id * table_name Schema.Source.Attr.t dynamic_field list
  [@@deriving show]

type schema_column =
  | Attr of attr located
  | Dynamic of param_id * attr dynamic_field list
  [@@deriving show, eq, json, jsonschema]

let schema_of_columns : schema_column list -> schema =
  List.concat_map (function
    | Attr { value; _ } -> [value]
    | Dynamic (_, l) -> List.map (fun f -> f.field_attr) l)

let drop_sources : schema_column_with_sources -> schema_column = function
  | AttrWithSources { value = { attr; _ }; pos } -> Attr { value = attr; pos }
  | DynamicWithSources (p, l) ->
    Dynamic (p, List.map (fun { field_id; field_attr = { Schema.Source.Attr.attr; _ }; join_deps } ->
      { field_id; field_attr = attr; join_deps }) l)

let monomorphic ret args = F (Typ ret, List.map (fun t -> Type.Typ t) args)
let fixed ret args = monomorphic (Type.depends ret) (List.map Type.depends args)

let fun_identity = F (Var 0, [Var 0])

let pp_func pp f =
  let open Format in
  let rec aux = function
  | Agg Self -> fprintf pp "|'a| -> 'a"
  | Agg Avg -> fprintf pp "|'a| -> float"
  | Agg Count -> fprintf pp "|'a| -> int"
  | Agg (With_order { with_order_kind = Group_concat; _ }) -> fprintf pp "|'a| -> text"
  | Agg (With_order { with_order_kind = Json_arrayagg; _ }) -> fprintf pp "|'a| -> json"
  | Agg (Typed (ret, args)) -> aux (F (ret, args))
  | Ret ret -> fprintf pp "_ -> %s" (Type.show ret)
  | Arith ret -> fprintf pp "'a -> 'a -> %s" (Type.show ret)
  | Membership -> fprintf pp "'a -> { 'a }+ -> %s" (Type.show_kind Bool)
  | Range -> fprintf pp "'a -> 'a -> 'a -> %s" (Type.show_kind Bool)
  | Like -> fprintf pp "%s -> %s -> %s" (Type.show_kind Text) (Type.show_kind Text) (Type.show_kind Bool)
  | Like_escape -> fprintf pp "%s -> %s -> %s" (Type.show_kind Bool) (Type.show_kind Text) (Type.show_kind Bool)
  | F (ret, args) -> fprintf pp "%s -> %s" (String.concat " -> " @@ List.map Type.string_of_tyvar args) (Type.string_of_tyvar ret)
  | Col_assign { ret_t=ret; col_t; arg_t } -> aux (F (ret, [col_t; arg_t]))
  | Null_handling (Coalesce (ret, each_arg)) -> fprintf pp "{ %s }+ -> %s" (Type.string_of_tyvar each_arg) (Type.string_of_tyvar ret)
  | Null_handling nulls -> let ret, args = null_handling_signature nulls 2 in aux (F (ret, args))
  | Comparison op -> let ret, args = comparison_signature op in aux (F (ret, args))
  | Quantified_comparison { op; quantifier } ->
    let ret, _ = comparison_signature op in
    fprintf pp "'a -> %s { 'a } -> %s"
      (match quantifier with `Any -> "any" | `All -> "all")
      (Type.string_of_tyvar ret)
  | Logical _ -> fprintf pp "'a -> 'a -> %s" (Type.show_kind Bool)
  | Negation -> fprintf pp "'a -> %s" (Type.show_kind Bool)
  | Element_access -> fprintf pp "Array('a) | Map('k, 'a) -> _ -> 'a"
  | Multi { ret; fixed_args; repeating_pattern } ->
      let fixed_str = match fixed_args with
        | [] -> ""
        | args -> String.concat " -> " (List.map Type.string_of_tyvar args) ^ " -> "
      in
      let repeating_str = String.concat ", " (List.map Type.string_of_tyvar repeating_pattern) in
      fprintf pp "%s[%s]* -> %s" fixed_str repeating_str (Type.string_of_tyvar ret)
  in
  aux f

let string_of_func = Format.asprintf "%a" pp_func

let is_grouping = function
  | Agg _ -> true
  | Col_assign _ | Ret _ | F _ | Multi _ | Null_handling _  | Comparison _ | Negation | Logical _
  | Quantified_comparison _ | Arith _ | Membership | Range | Like | Like_escape | Element_access -> false

module Function : sig

val lookup : string -> int -> Source_type.t func
val names : unit -> string list

val add : int -> Source_type.t func -> string -> unit
val exclude : int -> string -> unit
val monomorphic : Type.t -> Type.t list -> string -> unit
val multi : ret:Type.tyvar -> Type.tyvar -> string -> unit
val multi_polymorphic : string -> unit
val add_multi: Source_type.t func -> string -> unit
val sponge : Source_type.t func
val add_fixed_then_pairs : ret:Type.tyvar -> fixed_args:Type.tyvar list -> repeating_pattern:Type.tyvar list -> string -> unit

type registry
val snapshot : unit -> registry
val restore : registry -> unit

end = struct

type registry = (string * int option, Source_type.t func option) Hashtbl.t

let h : registry = Hashtbl.create 10

let snapshot () = Hashtbl.copy h
let restore = hashtbl_restore h

let add_ narg typ name =
  let name = String.lowercase_ascii name in
  if Hashtbl.mem h (name,narg) then
    let func = match narg with None -> sprintf "%S" name | Some n -> sprintf "%S of %d arguments" name n in
    fail "Function %s already registered" func
  else
    Hashtbl.add h (name,narg) typ

let exclude narg name = add_ (Some narg) None name
let add_multi typ name = add_ None (Some typ) name
let add narg typ name = add_ (Some narg) (Some typ) name

let sponge =
  let open Type in
  let any = depends Any in
  Multi { ret = Typ any; fixed_args = []; repeating_pattern = [Typ any] }

let lookup name narg =
  let name = String.lowercase_ascii name in
  match Hashtbl.find h (name,Some narg) with
  | None ->
    eprintfn "W: wrong number of arguments for known function %S, treating as untyped" name;
    sponge
  | Some t -> t
  | exception _ ->
  match Hashtbl.find h (name,None) with
  | None -> assert false
  | Some t -> t
  | exception _ ->
    eprintfn "W: unknown function %S of %d arguments, treating as untyped" name narg;
    sponge

let names () =
  Hashtbl.fold (fun (name, _) typ acc -> match typ with Some _ -> name :: acc | None -> acc) h []
  |> List.sort_uniq String.compare

let monomorphic ret args name = add (List.length args) (monomorphic ret args) name
let multi_polymorphic name =
  add_multi (Multi { ret = Var 0; fixed_args = []; repeating_pattern = [Var 0] }) name

let multi ~ret args name =
  add_multi (Multi { ret; fixed_args = []; repeating_pattern = [args] }) name

let add_fixed_then_pairs ~ret ~fixed_args ~repeating_pattern name =
  add_multi (Multi { ret; fixed_args; repeating_pattern }) name

end

let () =
  let open Type in
  let open Function in
  let (||>) x f = List.iter f x in
  let int = strict Int in
  let float = strict Float in
  let text = strict Text in
  let json = strict Json in
  let json_path = strict Json_path in
  let datetime = strict Datetime in
  let bool = strict Bool in
  "count" |> add 0 (Agg Count); (* count( * ) - asterisk is treated as no parameters in parser *)
  "count" |> add 1 (Agg Count);
  ["max";"min";"sum";] ||> add 1 (Agg Self);
  "avg" |> add 1 (Agg (Avg));
  ["max";"min"] ||> multi_polymorphic; (* sqlite3 *)
  ["lower";"upper";"unhex";"md5";"sha";"sha1";"sha2"; "trim"; "to_base64"] ||> monomorphic text [text];
  "hex" |> monomorphic text [int];
  "length" |> monomorphic int [text];
  ["random"] ||> monomorphic int [];
  "rand" |> monomorphic int [];
  "rand" |> monomorphic int [int];
  "floor" |> monomorphic int [float];
  "nullif" |> add 2 (Null_handling Null_if);
  "ifnull" |> add 2 (Null_handling If_null);
  ["least";"greatest";] ||> multi_polymorphic;
  "strftime" |> exclude 1; (* requires at least 2 arguments *)
  ["concat";"concat_ws";"strftime"] ||> multi ~ret:(Typ (depends Text)) (Typ (depends Text));
  "date" |> monomorphic datetime [datetime];
  "time" |> monomorphic text [datetime];
  "julianday" |> multi ~ret:(Typ float) (Typ text);
  "from_unixtime" |> monomorphic datetime [int];
  "from_unixtime" |> monomorphic text [int;text];
  ["pow"; "power"] ||> monomorphic float [float;int];
  "unix_timestamp" |> monomorphic int [];
  "unix_timestamp" |> monomorphic int [datetime];
  ["extract"; "dayofmonth";"dayofweek";"dayofyear";] ||> monomorphic int [datetime];
  "last_day" |> monomorphic datetime [datetime];
  ["microsecond"; "second"; "minute"; "hour"; "day"; "week"; "month"; "quarter"; "year" ] ||> monomorphic int [datetime];
  ["current_date";"current_timestamp";"current_time";"localtime";"localtimestamp";"now" ] ||> monomorphic datetime [];
  "getdate" |> monomorphic datetime [];
  ["timestampdiff";"timestampadd"] ||> monomorphic int [strict @@ Datetime;datetime;datetime];
  ["date_add";"date_sub"] ||> monomorphic datetime [datetime; strict @@ Datetime];
  ["date_format";"time_format"] ||> monomorphic text [datetime; text];
  "convert_tz" |> monomorphic (nullable Datetime) [datetime; text; text];
  "str_to_date" |> monomorphic datetime [text;text];
  "any_value" |> add 1 (F (Var 0,[Var 0])); (* 'a -> 'a but not aggregate *)
  ["substring"; "sha2"] ||> monomorphic text [text; int];
  "substring" |> monomorphic text [text; int; int];
  "substring_index" |> monomorphic text [text; text; int];
  "replace" |> monomorphic text [text; text; text];
  "last_insert_id" |> monomorphic int [];
  "last_insert_id" |> monomorphic int [int];
  add_multi Type.(Null_handling (Coalesce (Var 0, Var 0))) "coalesce";
  "uuid" |> monomorphic text [];
  "uuid_short" |> monomorphic int [];
  "is_uuid" |> monomorphic bool [text];
  "makedate" |> monomorphic datetime [int; int];
  "similarity" |> monomorphic float [text; text];
  "word_similarity" |> monomorphic float [text; text];
  "strict_word_similarity" |> monomorphic float [text; text];
  (*
     Any is used instead of Var because MySQL JSON functions have unique semantics:

   1. ACCEPT ANY DATA TYPE: MySQL JSON functions accept values of any type
      and automatically serialize them to JSON according to built-in rules

   2. PRESERVE TYPES IN JSON: each type is serialized differently:
      - Numbers → JSON numbers (123 → 123)
      - Strings → JSON strings ("text" → "text")
      - Booleans → JSON booleans (true → true)
      - NULL → JSON null
      - JSON-like strings remain STRINGS: '{"a":1}' → "{\"a\":1}" (not parsed!)

   3. ONLY RESULTS OF JSON FUNCTIONS become JSON objects:
      JSON_SET(data, '$.obj', JSON_OBJECT('key', 'value'))  -- JSON object
      JSON_SET(data, '$.str', '{"key": "value"}')           -- string!

   4. CRITICAL: different values in a single call can have DIFFERENT types

      Example of valid MySQL query:
      JSON_SET(
        data,
        '$.user.name',    'Alice',              -- Text
        '$.user.age',     25,                   -- Int
        '$.user.active',  true,                 -- Bool
        '$.user.score',   99.5,                 -- Float
        '$.user.meta',    JSON_OBJECT('x', 1)   -- Json
      )

   WHY NOT Var 0:
   If we used ~repeating_pattern:[Typ json_path; Var 0], then:
   - First value 'Alice' (Text) → Var 0 becomes Text
   - Second value 25 (Int) → requires Text, but gets Int → TYPE ERROR
   - Valid MySQL query would be rejected!

   WHY NOT fresh Var for each cycle:
   Consider this example:
   JSON_ARRAY_APPEND(
     data,
     '$[0].items',     123,           -- Int
     '$[1].props',     "hello",       -- Text
     '$[2].flags',     true,          -- Bool
     '$[3].meta',      null,          -- Null
     '$[4].nested',    JSON_OBJECT('x', 'y')  -- Json
   )

   With fresh Var this would be:
   json -> json_path -> 'a -> json_path -> 'b -> json_path -> 'c -> json_path -> 'd -> json_path -> 'e -> json

  This is essentially an existential type: json -> (json_path -> ∃a. a)* -> json

   But this complicates implementation for the same effect as Any:
   - Fresh Var can be any type = Any
   - In our type system: | Any, t | t, Any -> `Order (t, t)
   - Any already correctly handles unification with any types

   Applied to: JSON_SET, JSON_ARRAY_APPEND, JSON_OBJECT, JSON_ARRAY, etc.
  *)
  "json_array_append" |> add_fixed_then_pairs
    ~ret:(Typ (depends Json))
    ~fixed_args:[Typ (depends Json); Typ json_path; Typ (depends Any)]
    ~repeating_pattern:[Typ json_path; Typ (depends Any)];
  "json_search" |> monomorphic ((nullable Json)) [json; strict One_or_all; text];
  "json_search" |> add_fixed_then_pairs
    ~ret:(Typ (nullable Json))
    ~fixed_args:[Typ json; Typ (strict One_or_all); Typ text; Typ text]
    ~repeating_pattern:[Typ json_path];
  "json_remove" |> add_fixed_then_pairs
    ~ret:(Typ (depends Json))
    ~fixed_args:[Typ (depends Json); Typ (depends Json_path)]
    ~repeating_pattern:[Typ (depends Json_path)];
  "json_set" |> add_fixed_then_pairs
    ~ret:(Typ (depends Json))
    ~fixed_args:[(Typ (depends Json)); Typ (depends Json_path); Typ (depends Any)]
    ~repeating_pattern:[Typ (depends Json_path); Typ (depends Any)];
  "json_array" |> multi ~ret:(Typ json) (Typ (depends Any));
  "json_object" |> add 0 (F (Typ json, []));
  "json_object" |> add_fixed_then_pairs
    ~ret:(Typ json)
    ~fixed_args:[Typ text; Typ (depends Any)]
    ~repeating_pattern:[Typ text; Typ (depends Any)];
  "json_contains" |> add 2 (F (Typ (nullable Bool), [Typ json; Typ json]));
  "json_contains" |> add 3 (F (Typ (nullable Bool), [Typ json; Typ json; Typ json_path]));
  "json_unquote" |> monomorphic (depends Text) [depends (Json)];
  "json_extract" |> add_fixed_then_pairs
    ~ret:(Typ (nullable Json))
    ~fixed_args:[Typ json; Typ json_path]
    ~repeating_pattern:[Typ json_path];
  "json_array_insert" |> add_fixed_then_pairs
    ~ret:(Typ (depends Json))
    ~fixed_args:[Typ json; Typ json_path; Typ (strict Any)]
    ~repeating_pattern:[Typ json_path; Typ (strict Any)];
  "json_contains_path" |> add_fixed_then_pairs
    ~ret:(Typ (depends Bool))
    ~fixed_args:[Typ (depends Json); Typ (depends One_or_all); Typ (depends Json_path)]
    ~repeating_pattern:[Typ (depends Json_path)];
  "json_depth" |> add 1 (F (Typ (depends Int), [Typ (strict Json)]));
  "json_insert" |> add_fixed_then_pairs
    ~ret:(Typ (depends Json))
    ~fixed_args:[Typ json; Typ json_path; Typ (strict Any)]
    ~repeating_pattern:[Typ json_path; Typ (strict Any)];
  "json_keys" |> add 1 (F (Typ (depends Json), [Typ json]));
  "json_keys" |> add 2 (F (Typ (depends Json), [Typ json; Typ json_path]));
  "json_length" |> add 1 (F (Typ (strict Int), [Typ json]));
  "json_length" |> add 2 (F (Typ (strict Int), [Typ json; Typ json_path]));
  "json_merge" |> multi ~ret:(Typ (depends Json)) (Typ json);
  "json_merge_patch" |> multi ~ret:(Typ (depends Json)) (Typ json);
  "json_merge_preserve" |> multi ~ret:(Typ (depends Json)) (Typ json);
  "json_pretty" |> monomorphic (depends Text) [json];
  "json_quote" |> monomorphic (depends Text) [text];
  "json_replace" |> add_fixed_then_pairs
    ~ret:(Typ (depends Json))
    ~fixed_args:[Typ json; Typ json_path; Typ (strict Any)]
    ~repeating_pattern:[Typ json_path; Typ (strict Any)];
  "json_storage_size" |> add 1 (F (Typ (depends Int), [Typ json]));
  "json_type" |> add 1 (F (Typ (depends Text), [Typ json]));
  "json_valid" |> add 1 (F (Typ (depends Bool), [Typ text]));
  ()
