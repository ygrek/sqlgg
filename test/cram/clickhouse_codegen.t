ClickHouse schemas are useful for query analysis, but the schema registry does
not preserve storage clauses or native column types for SQL export.

  $ cat > schema.sql <<'SQL'
  > CREATE TABLE events (id Int32, label LowCardinality(String))
  > ENGINE = MergeTree() ORDER BY id;
  > SQL
  $ sqlgg -no-header -dialect clickhouse -gen sql -base schema.sql > exported.sql
  -gen sql cannot export a ClickHouse schema faithfully
  [1]
  $ test ! -s exported.sql
  $ sqlgg -no-header -dialect clickhouse -gen sql -open schema.sql -dialect mysql > exported.sql
  -gen sql cannot export a ClickHouse schema faithfully
  [1]
  $ test ! -s exported.sql
  $ sqlgg -no-header -dialect clickhouse -gen sql schema.sql -dialect mysql > exported.sql
  -gen sql cannot export a ClickHouse schema faithfully
  [1]
  $ test ! -s exported.sql

Schema diff and migration generation reject ClickHouse even when there is no
schema delta. No code or migration log is written.

  $ sqlgg -no-header -dialect clickhouse -diff -gen sql -base schema.sql -target schema.sql
  -diff is not supported for dialect clickhouse
  [1]
  $ sqlgg -no-header -dialect clickhouse -migrate -gen caml -initial schema.sql -target schema.sql -migrations-file migrations.sql
  -migrate is not supported for dialect clickhouse
  [1]
  $ test ! -e migrations.sql
  $ sqlgg migrations generate --dialect clickhouse --lang ocaml --schema schema.sql --migrations migrations.sql --module Events
  sqlgg migrations: the migration runtime does not support --dialect clickhouse
                    yet (supported: mysql, tidb)
  [2]
  $ test ! -e migrations.sql

Generators without a type mapping reject the query, identifying its name and
the unsupported type. They do not emit source for preceding statements either.

  $ cat > containers.sql <<'SQL'
  > -- @previous
  > SELECT 1;
  > -- @read_container
  > SELECT [1, NULL] AS xs;
  > SQL
  $ for lang in cxx java csharp; do
  >   sqlgg -static-header -dialect clickhouse -gen "$lang" containers.sql > generated.out 2> generated.err
  >   test "$?" -ne 0 && test ! -s generated.out || exit 1
  >   grep -o 'type .* (in query "[^"]*")' generated.err
  > done
  type Array(Int?) is not supported by the C++ generator (in query "read_container")
  type Array(Int?) is not supported by the Java generator (in query "read_container")
  type Array(Int?) is not supported by the C# generator (in query "read_container")

Java and C# also report missing mappings for scalar types; named parameters
receive the same diagnostic as result columns.

  $ cat > unsigned.sql <<'SQL'
  > CREATE TABLE events (id UInt64);
  > -- @by_id
  > SELECT 1 FROM events WHERE id = @id;
  > SQL
  $ for lang in java csharp; do
  >   sqlgg -no-header -dialect clickhouse -gen "$lang" unsigned.sql > generated.out 2> generated.err
  >   test "$?" -ne 0 && test ! -s generated.out || exit 1
  >   grep -o 'type .* (in query "[^"]*")' generated.err
  > done
  type UInt64 is not supported by the Java generator (in query "by_id")
  type UInt64 is not supported by the C# generator (in query "by_id")

XML retains the established scalar spelling inside nested types.

  $ printf '%s\n' 'CREATE TABLE labels (xs Array(Nullable(Decimal(9, 2))));' | sqlgg -no-header -dialect clickhouse -gen xml - | grep -o 'type="[^"]*"'
  type="Array(Decimal?)"
