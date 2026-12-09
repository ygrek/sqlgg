ClickHouse brackets delimit arrays; only the string inside the array is opaque.

  $ printf "%s\n" "SELECT ['a];b'] AS xs; SELECT 1;" | sqlgg -no-header -dialect clickhouse -gen xml - > clickhouse.xml
  $ grep -c '<stmt ' clickhouse.xml
  2
  $ printf "%s\n" "SELECT ['a];b'] AS xs; SELECT 1;" | sqlgg ir -dialect clickhouse > clickhouse.json
  $ grep -o '"sql":"[^"]*"' clickhouse.json
  "sql":"SELECT ['a];b'] AS xs"
  "sql":"SELECT 1"

SQLite brackets quote identifiers, including semicolons.

  $ printf "%s\n" "SELECT 1 AS [a;b]; SELECT 1;" | sqlgg -no-header -dialect sqlite -gen xml - > sqlite.xml
  $ grep -c '<stmt ' sqlite.xml
  2

The PPX also accepts ClickHouse settings and uses the selected syntax to split SQL.

  $ printf '%s\n' '(lang dune 3.9)' > dune-project
  $ cat > dune <<'EOF'
  > (library
  >  (name queries)
  >  (modules queries)
  >  (libraries sqlgg.traits)
  >  (preprocess
  >   (pps sqlgg.ppx -- -dialect clickhouse,aggregate_functions_null_for_empty=1)))
  > EOF
  $ cat > queries.ml <<'EOF'
  > module Make (T : Sqlgg_traits.M_io) = struct
  >   let contains = [%sql {|SELECT has(['a];b'], 'a];b') AS present|}]
  >   let total db : T.Types.Int.t option T.IO.future =
  >     [%sql {|SELECT sum(1) AS total|}] db
  > end
  > EOF
  $ dune build --root .

  $ sed 's/aggregate_functions_null_for_empty=1/aggregate_functions_null_for_empty=2/' dune > dune.invalid
  $ mv dune.invalid dune
  $ dune build --root . > pp-error 2>&1
  [1]
  $ grep -o 'invalid value "2" for ClickHouse setting aggregate_functions_null_for_empty (expected 0 or 1)' pp-error | sort -u
  invalid value "2" for ClickHouse setting aggregate_functions_null_for_empty (expected 0 or 1)
