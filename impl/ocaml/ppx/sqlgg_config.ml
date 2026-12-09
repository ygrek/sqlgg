let version = "unknown"
let gen_header : [ `Full | `Without_timestamp | `Static ] option ref = ref None
let semantics = ref (Sqlgg.Dialect_semantics.default Sqlgg.Dialect.MySQL)
