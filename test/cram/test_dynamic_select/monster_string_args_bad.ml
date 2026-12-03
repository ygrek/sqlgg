module Check (T : Sqlgg_traits.M with
  type Types.Int.t = int64 and
  type Types.Text.t = string and
  type Types.Decimal.t = float and
  type Types.Any.t = string) = struct

  module Sql = Output.Sqlgg(T)
  open Sql.Monster_nested

  let _col = monster 2L 1L "then_v" "else_v" (Some 10.0) ["a"; "b"] [(1L, 10L)]
end
