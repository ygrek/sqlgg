(** The type a stored column is declared with, as precisely as [=] on it needs:
    [Sql.Type.kind] merges declared types whose values compare differently *)

type collation =
  | Default_collation
  | Other_collation (** an explicit COLLATE, or a column known only by its type kind *)
[@@deriving json, jsonschema] [@@compact_variants]

type family =
  | Integer
  | Text
  | Binary
  | Uuid
  | Boolean
  | Temporal of Sql.Source_type.datetime_flavor (** a TIMESTAMP has no time zone clause, which sqlgg does not parse *)
[@@deriving eq, json, jsonschema] [@@compact_variants]

type t =
  | Declared of { family : family; collation : collation }
  | Opaque (** no declared type, or one whose equality sqlgg does not model *)
[@@deriving json, jsonschema]

(* BLOB and DATETIME kinds each merge declared types that compare differently; a DECIMAL may
   meet its value as a double, and floating-point types do not compare exactly *)
let kind_family : Sql.Type.kind -> family option = function
  | Int | UInt64 -> Some Integer
  | Text -> Some Text
  | Bool -> Some Boolean
  | Blob | Datetime | Decimal _ | Float | Union _ | StringLiteral _ | FloatingLiteral _ | Json_path | One_or_all | Json
  | Any | Row_field _ -> None

(** A column of a query keeps PK/UNIQUE only when it passes a stored column through unchanged,
    and with it the stored column's type kind *)
let of_query_column (attr : Sql.attr) =
  match Sql.unique_keys [ attr ], kind_family attr.domain.t with
  | _ :: _, Some family -> Declared { family; collation = Other_collation }
  | [], (Some _ | None) | _ :: _, None -> Opaque

let of_declaration ~(collation : string Sql.located option) (kind : Sql.Source_type.kind) =
  let family =
    match kind with
    | Int _ -> Some Integer
    (* floating-point types do not compare exactly, and PostgreSQL int2..int8 parse as floats *)
    | Float _ -> None
    | Text _ -> Some Text
    | Blob Uuid -> Some Uuid
    | Blob (PlainBlob _ | Varbinary _ | Binary) -> Some Binary
    | Datetime flavor -> Some (Temporal flavor)
    | Infer kind -> kind_family kind
  in
  match family, collation with
  | Some family, None -> Declared { family; collation = Default_collation }
  | Some family, Some _ -> Declared { family; collation = Other_collation }
  | None, (Some _ | None) -> Opaque
