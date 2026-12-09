Completion works inside a ClickHouse array, but not inside a string literal.
The semicolon in the literal does not split the statement.

  $ mkdir clickhouse
  $ printf '%s\n' '{"dialect":"clickhouse"}' > clickhouse/sqlgg.json
  $ cat > clickhouse/q.sql <<'EOF'
  > CREATE TABLE items (id Int64);
  > SELECT [id] AS ids FROM items;
  > SELECT ['a];b'] AS xs; SELECT 1;
  > EOF
  $ ./ask.exe clickhouse/q.sql diags 'complete-fields:[i^' "complete:a];^"
  ### diags
  ### complete-fields:[i^
  replace 2:8-2:10
  id  Int — items
  ### complete:a];^
  replace 3:12-3:12

SQLite bracket identifiers remain opaque to completion.

  $ mkdir sqlite
  $ printf '%s\n' '{"dialect":"sqlite"}' > sqlite/sqlgg.json
  $ printf '%s\n' 'SELECT 1 AS [a;b]; SELECT 1;' > sqlite/q.sql
  $ ./ask.exe sqlite/q.sql diags 'complete:a;^'
  ### diags
  ### complete:a;^
  replace 1:12-1:17

Changing only the project settings invalidates the schema and document caches.
Invalid settings report the same error as the CLI; correcting them restores analysis.

  $ printf '%s\n' 'CREATE TABLE items (id Int64);' > clickhouse/schema.sql
  $ ./project_cache.exe clickhouse
  Int
  Int?
  clickhouse/sqlgg.json: invalid value "2" for ClickHouse setting data_type_default_nullable (expected 0 or 1)
  Int
