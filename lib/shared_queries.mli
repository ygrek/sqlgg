type entry = private {
  name : string;
  sql : string;
  select : Sql.select_full;
  props : Props.t list;
}
[@@deriving json, jsonschema]

type t

val add : name:string -> sql:string -> select:Sql.select_full -> props:Props.t list -> unit

val get : string -> entry

val entries : unit -> entry list

val snapshot : unit -> t
val restore : t -> unit
