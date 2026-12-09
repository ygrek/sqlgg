Constructor arguments take their types from the expected container, including
inside nested constructor calls.

  $ cat > containers.sql <<'EOF'
  > CREATE TABLE containers (
  >   xs Array(Int64),
  >   nested Array(Array(Nullable(String))),
  >   attrs Map(String, UInt64),
  >   pair Tuple(UInt64, Tuple(Nullable(Int64), String)),
  >   idx Nullable(Int64),
  >   map_index Nullable(String)
  > );
  > EOF
  $ sqlgg -no-header -dialect clickhouse -gen none containers.sql -gen xml - <<'EOF' | sed '/<table /,$d' | grep '<value '
  > SELECT 1 AS one FROM containers
  > WHERE xs = [@x] AND nested = array([@leaf])
  >   AND map(@mk, @mv) = attrs AND pair = tuple(@id, (@i, @s));
  > EOF
     <value name="x" type="Int"/>
     <value name="leaf" type="Text" nullable="true"/>
     <value name="mk" type="Text"/>
     <value name="mv" type="UInt64"/>
     <value name="id" type="UInt64"/>
     <value name="i" type="Int" nullable="true"/>
     <value name="s" type="Text"/>
     <value name="one" type="Int"/>

  $ sqlgg -no-header -dialect clickhouse -gen none containers.sql -gen xml - <<'EOF' | sed '/<table /,$d' | grep '<value '
  > INSERT INTO containers (xs, nested, attrs, pair)
  > VALUES ([@x], [[@leaf]], map(@mk, @mv), (@id, (@i, @s)));
  > EOF
     <value name="x" type="Int"/>
     <value name="leaf" type="Text" nullable="true"/>
     <value name="mk" type="Text"/>
     <value name="mv" type="UInt64"/>
     <value name="id" type="UInt64"/>
     <value name="i" type="Int" nullable="true"/>
     <value name="s" type="Text"/>

Tuple comparisons account for nullable components recursively. The tuple
itself is still not nullable.

  $ sqlgg -no-header -dialect clickhouse -gen none containers.sql -gen xml - <<'EOF' | sed '/<table /,$d' | grep '<value '
  > SELECT pair = tuple(1, tuple(2, 'x')) AS eq,
  >        pair > tuple(1, tuple(2, 'x')) AS gt,
  >        pair IS NULL AS is_null,
  >        tuple(nested[1], 1) = tuple(['x'], 1) AS array_in_tuple
  > FROM containers;
  > EOF
     <value name="eq" type="Bool" nullable="true"/>
     <value name="gt" type="Bool" nullable="true"/>
     <value name="is_null" type="Bool"/>
     <value name="array_in_tuple" type="Bool"/>

Bracket notation and arrayElement have the same typing rules for arrays and
maps. An out-of-bounds index or missing key uses the element type's default,
but a nullable index can return NULL.

  $ sqlgg -no-header -dialect clickhouse -gen none containers.sql -gen xml - <<'EOF' | sed '/<table /,$d' | grep '<value '
  > SELECT xs[@i] AS positional, arrayElement(attrs, @k) AS lookup,
  >        xs[idx] AS nullable_brackets, arrayElement(xs, idx) AS nullable_call,
  >        attrs[map_index] AS nullable_key, arrayElement(nested, idx) AS nested_array
  > FROM containers;
  > EOF
     <value name="i" type="Int"/>
     <value name="k" type="Text"/>
     <value name="positional" type="Int"/>
     <value name="lookup" type="UInt64"/>
     <value name="nullable_brackets" type="Int" nullable="true"/>
     <value name="nullable_call" type="Int" nullable="true"/>
     <value name="nullable_key" type="UInt64" nullable="true"/>
     <value name="nested_array" type="Array(Text?)"/>

  $ for expr in "xs['x']" "arrayElement(xs, 1.5)" "attrs[1]" "attrs[toDate('2000-01-01')]" "arrayElement(map(1, 'x'), 1.5)"; do
  >   if printf 'SELECT %s FROM containers;\n' "$expr" | sqlgg -no-header -dialect clickhouse -gen none containers.sql - > error 2>&1; then
  >     printf 'accepted: %s\n' "$expr"
  >   else
  >     grep -o 'cannot index[^"]*' error
  >   fi
  > done
  cannot index Array(Int) with StringLiteral (x)
  cannot index Array(Int) with FloatingLiteral (1.5)
  cannot index Map(Text, UInt64) with Int
  cannot index Map(Text, UInt64) with Datetime
  cannot index Map(Int, StringLiteral (x)) with FloatingLiteral (1.5)

  $ printf 'SELECT arrayElement([1]);\n' | sqlgg -no-header -dialect clickhouse -gen none - 2>&1 | grep -o 'wrong number of arguments.*'
  wrong number of arguments for ClickHouse function "arrayElement": 1

Keyword-shaped function names work with ClickHouse function syntax.

  $ printf "SELECT any(1) OVER () AS arbitrary, now('UTC') AS utc;\n" | sqlgg -no-header -dialect clickhouse -gen xml - | grep '<value '
     <value name="arbitrary" type="Int"/>
     <value name="utc" type="Datetime"/>

The conversion catalog preserves both overloads of toDateTime and the
single-argument nullable variant, independent of the call site's casing.

  $ printf "SELECT toDateTime(0) AS plain, TODATETIME(0, 'UTC') AS zoned, toDateTimeOrNull('bad') AS nullable;\n" | sqlgg -no-header -dialect clickhouse -gen xml - | grep '<value '
     <value name="plain" type="Datetime"/>
     <value name="zoned" type="Datetime"/>
     <value name="nullable" type="Datetime" nullable="true"/>
