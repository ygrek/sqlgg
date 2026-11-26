Query SETTINGS override the session for inference without affecting the next query.

  $ cat > schema.sql <<'SQL'
  > CREATE TABLE lhs (id Int64, n Nullable(Int64), xs Array(Int64));
  > CREATE TABLE rhs (id Int64, x Int64);
  > SQL
  $ sqlgg -no-header -dialect clickhouse,join_use_nulls=1 -gen none schema.sql -gen xml - <<'SQL' | grep -o '<value name="override_[a-z]*"[^>]*>'
  > SELECT rhs.x AS override_on FROM lhs LEFT JOIN rhs ON lhs.id = rhs.id;
  > SELECT rhs.x AS override_off FROM lhs LEFT JOIN rhs ON lhs.id = rhs.id SETTINGS join_use_nulls=false;
  > SELECT rhs.x AS override_after FROM lhs LEFT JOIN rhs ON lhs.id = rhs.id;
  > SQL
  <value name="override_on" type="Int" nullable="true"/>
  <value name="override_off" type="Int"/>
  <value name="override_after" type="Int" nullable="true"/>

  $ sqlgg -no-header -dialect clickhouse -gen none schema.sql -gen xml - <<'SQL' | grep -o '<value name="v[0-9]"[^>]*>'
  > SELECT n AS v1 FROM lhs WHERE n IN (NULL, 1);
  > SELECT n AS v2 FROM lhs WHERE n IN (NULL, 1) SETTINGS transform_null_in='true';
  > WITH q AS (SELECT n FROM lhs WHERE n IN (NULL, 1)) SELECT n AS v3 FROM q SETTINGS transform_null_in=1;
  > SELECT n AS v4 FROM lhs WHERE n IN (NULL, 1) FORMAT Values SETTINGS transform_null_in=+1;
  > SQL
  <value name="v1" type="Int"/>
  <value name="v2" type="Int" nullable="true"/>
  <value name="v3" type="Int" nullable="true"/>
  <value name="v4" type="Int" nullable="true"/>

  $ printf '%s\n' 'SELECT 1 SETTINGS max_threads=4, max_block_size=DEFAULT;' | sqlgg -dialect clickhouse -gen xml - | grep -o 'SETTINGS max_threads=[^"]*'
  SETTINGS max_threads=4, max_block_size=DEFAULT
  $ printf '%s\n' 'SELECT 1 SETTINGS join_use_nulls=2;' | sqlgg -dialect clickhouse -gen none - 2>&1 | grep -o 'ClickHouse query setting .*'
  ClickHouse query setting join_use_nulls requires 0, 1, true or false
  $ printf '%s\n' 'SELECT 1 SETTINGS max_threads=@threads;' | sqlgg -dialect clickhouse -gen none - 2>&1 | grep -o 'Parameters are not supported in ClickHouse SETTINGS'
  Parameters are not supported in ClickHouse SETTINGS

The function and clause both unfold rows; an ungrouped aggregate can collapse the rows again.

  $ sqlgg -no-header -dialect clickhouse -gen none schema.sql -gen xml - <<'SQL' | grep -o 'cardinality="[^"]*"'
  > SELECT arrayJoin([10, 20]) AS x;
  > SELECT 1 WHERE arrayJoin([10, 20]) > 0;
  > SELECT arrayJoin([10, 20]) AS x LIMIT 1;
  > SELECT count() FROM lhs ARRAY JOIN xs;
  > SELECT count(arrayJoin(xs)) FROM lhs;
  > SELECT arrayJoin(groupArray(id)) FROM lhs;
  > SQL
  cardinality="n"
  cardinality="n"
  cardinality="0,1"
  cardinality="1"
  cardinality="1"
  cardinality="n"

INSERT SELECT uses the same assignment checks as VALUES. A default for an entire
column does not replace NULL inside a container.

  $ sqlgg -dialect clickhouse -gen none schema.sql -gen none - <<'SQL' 2>&1 | grep -o 'Cannot assign nullable value to a non-nullable column'
  > INSERT INTO lhs (id) SELECT NULL;
  > SQL
  Cannot assign nullable value to a non-nullable column
  $ sqlgg -dialect clickhouse -gen none schema.sql -gen none - <<'SQL'
  > INSERT INTO lhs (id) SELECT NULL SETTINGS insert_null_as_default=1;
  > SQL
  $ sqlgg -dialect clickhouse,insert_null_as_default=1 -gen none schema.sql -gen none - <<'SQL' 2>&1 | grep -o 'Cannot assign nullable value to a non-nullable column'
  > INSERT INTO lhs (xs) SELECT [1, NULL];
  > SQL
  Cannot assign nullable value to a non-nullable column

The host type for a native parameter is mapped as usual; its SQL type is preserved.

  $ sqlgg -no-header -dialect clickhouse -params clickhouse -gen xml - <<'SQL' | grep -o '{[^}]*}'
  > SELECT @ts::DateTime64(6, 'UTC') AS ts, @tags::Array(FixedString(8)) AS tags;
  > SQL
  {ts:DateTime64(6, 'UTC')}
  {tags:Array(FixedString(8))}

  $ printf '%s\n' 'SELECT @ts::datetime NULL AS ts, @flag::BOOL NULL AS flag;' | sqlgg -no-header -dialect mysql -params clickhouse -gen xml - | grep -o '{[^}]*}'
  {ts:Nullable(DateTime)}
  {flag:Nullable(Bool)}

Formats whose names are SQL keywords still work.

  $ printf '%s\n' 'SELECT 1 FORMAT Null;' 'SELECT 1 FORMAT Values;' | sqlgg -dialect clickhouse -gen none -
