Uses of a relation slot that cannot be supported whatever relation is chosen:

  $ cat > ddl.sql <<'SQL'
  > CREATE TABLE users (id INT NOT NULL, name TEXT);
  > CREATE TABLE logs (id INT NOT NULL, msg TEXT);
  > SQL
  $ check() { printf '%s\n' "$1" > q.sql; sqlgg -no-header -gen none ddl.sql -gen caml q.sql 2>&1 >/dev/null | grep -E '^At|exception' | sed 's/^Fatal error: exception //'; }

  $ check 'SELECT COUNT(1) FROM @s;'
  At : @s
  relation slot @s requires an alias: FROM @s AS alias
  $ check 'SELECT * FROM @s AS s;'
  At : *
  SELECT * cannot expand a relation slot, list the columns explicitly
  $ check 'SELECT s.* FROM @s AS s;'
  At : s.*
  s.* cannot expand a relation slot, list the columns explicitly
  $ check 'SELECT 1 FROM users u NATURAL JOIN @s AS s;'
  At : NATURAL JOIN @s AS s
  NATURAL JOIN and JOIN ... USING are not supported with relation slots, use ON
  $ check 'SELECT 1 FROM users u JOIN @s AS s USING (id);'
  At :  JOIN @s AS s USING (id)
  NATURAL JOIN and JOIN ... USING are not supported with relation slots, use ON
  $ check 'WITH RECURSIVE r AS (SELECT s.id FROM @s AS s) SELECT id FROM r;'
  At : @s
  relation slots are not supported inside recursive CTEs
  $ check "UPDATE users u JOIN @s AS s ON s.id = u.id SET u.name = 'x';"
  At : @s
  relation slots are supported only in SELECT statements
  $ check 'SELECT name FROM @s AS s;'
  At : name
  column name of a relation slot must be qualified with the slot alias
  $ check 'SELECT s.id FROM @s AS s WHERE s.id = @s;'
  At : @s
  parameter s is used both as a relation slot and as a value
  $ check 'SELECT s.id FROM @s AS s (a);'
  At : s
  column aliases are not supported for relation slots

When no relation fits, the reasons are listed in declaration order:

  $ check 'SELECT s.nope FROM @s AS s;'
  At : @s
  Failure("no relation is compatible with relation slot @s\n  users: missing attribute : nope\n  logs: missing attribute : nope")

Types that depend on the relation chosen can only be result columns and named parameters:

  $ printf 'CREATE TABLE tags (id TEXT NOT NULL, name TEXT);\n' >> ddl.sql
  $ check 'SELECT COUNT(1) FROM @s AS s WHERE s.id IN @ids;'
  At : @ids
  the type of the values of this list depends on a relation slot, not supported yet
  $ check 'SELECT COUNT(1) FROM @s AS s WHERE s.id = ?;'
  At : ?
  name this parameter, its type depends on a relation slot

A statement is typed once, the columns of its slots left open, however many slots it has:
the same is rejected with one slot or with several:

  $ check 'SELECT COUNT(1) FROM (SELECT a.id FROM @a AS a WHERE (a.id, a.name) IN @pairs) t WHERE EXISTS (SELECT 1 FROM @b AS b WHERE b.id = t.id);'
  At : @pairs
  the type of the values of this list depends on a relation slot, not supported yet

A column of a slot returned by a subquery is still a column of the slot, what it is compared with
outside of the subquery is asked of the relation chosen:

  $ check 'SELECT COUNT(1) FROM @a AS a WHERE a.id IN (SELECT b.id FROM @b AS b);'
  $ check 'SELECT COUNT(1) FROM @a AS a WHERE EXISTS (SELECT 1 FROM @b AS b WHERE b.id = a.id);'

A column referenced without a table must not be a column of the relation chosen, such relations are not offered:

  $ printf 'SELECT s.id, msg FROM logs JOIN @s AS s ON s.id IS NOT NULL;\n' > q.sql
  $ sqlgg -no-header -gen none ddl.sql -gen caml q.sql | grep -o 'let table_[a-z]*' | sort -u
  let table_tags
  let table_users

The relation is an argument of the whole statement, a slot cannot be in a part of it that is there or not at runtime:

  $ check 'SELECT 1 FROM users u WHERE @c { A { EXISTS (SELECT 1 FROM @s AS s) } | B { TRUE } };'
  At : @s
  a relation slot cannot be inside a choice
  $ check 'SELECT 1 FROM users u WHERE { u.id = @x AND EXISTS (SELECT 1 FROM @s AS s) }?;'
  At : @s
  a relation slot cannot be inside an optional part of the statement

A reusable query naming two columns the same is not offered:

  $ printf -- '-- @twice | include: reuse\nSELECT id, name AS id FROM users;\n-- @pick\nSELECT s.nope FROM @s AS s;\n' > q.sql
  $ sqlgg -no-header -gen none ddl.sql -gen caml q.sql 2>&1 >/dev/null | grep -o '&twice: [a-z ]*'
  &twice: has several columns of one name

Only the OCaml generators support relation slots:

  $ printf 'SELECT s.id FROM @s AS s;\n' > q.sql
  $ for g in xml cxx java csharp; do sqlgg -no-header -gen none ddl.sql -gen $g q.sql 2>&1 >/dev/null | grep exception | sed 's/^Fatal error: exception //'; done
  Failure("relation slot @s is supported only by the OCaml generators, not by xml")
  Failure("relation slot @s is supported only by the OCaml generators, not by cxx")
  Failure("relation slot @s is supported only by the OCaml generators, not by java")
  Failure("relation slot @s is supported only by the OCaml generators, not by csharp")

Relation names that are not plain identifiers are quoted for the dialect, quotes inside them are doubled:

  $ printf 'CREATE TABLE `odd``name` (id INT NOT NULL);\nCREATE TABLE `order` (id INT NOT NULL);\n' > quoted.sql
  $ sqlgg -no-header -gen none quoted.sql -gen caml q.sql | grep -o 'sql = ".*' | sort -u
  sql = "`odd``name`";
  sql = "`order`";
  $ sqlgg -no-header -dialect sqlite -gen none quoted.sql -gen caml q.sql | grep -o 'sql = ".*' | sort -u
  sql = "\"odd`name\"";
  sql = "\"order\"";

Two enums are the same SQL kind for two slots only if they have the same values, however the values are spelled:

  $ printf "CREATE TABLE one (v ENUM('a_b','c') NOT NULL);\nCREATE TABLE two (v ENUM('a','b_c') NOT NULL);\n" > enums.sql
  $ printf 'SELECT COUNT(1) AS n FROM @l AS l JOIN @r AS r ON l.v = r.v;\n' > q.sql
  $ sqlgg -no-header -gen none enums.sql -gen caml q.sql | grep -o 'let table_[a-z]* : .*' | sort -u
  let table_one : [ `Enum_a_5fb__c ] t =
  let table_two : [ `Enum_a__b_5fc ] t =
