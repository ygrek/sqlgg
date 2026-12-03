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

The type of a result column or of a parameter has to be the same whatever relation is chosen, for now:

  $ printf 'CREATE TABLE tags (id TEXT NOT NULL, name TEXT);\n' >> ddl.sql
  $ check 'SELECT s.id FROM @s AS s;'
  At : s.id
  the type of column id depends on the relation chosen for @s, not supported yet
  $ check 'SELECT COUNT(1) FROM @s AS s WHERE s.id = @id;'
  At : @id
  the type of parameter @id depends on the relation chosen for @s, not supported yet
  $ check 'SELECT COUNT(1) FROM @s AS s WHERE s.id IN @ids;'
  At : @ids
  the type of parameter @ids depends on the relation chosen for @s, not supported yet
  $ check 'SELECT COUNT(1) FROM @s AS s WHERE s.id = ?;'
  At : ?
  the type of this parameter depends on the relation chosen for @s, not supported yet

So is a value made of a column of a slot and of something else, and several slots in one statement:

  $ check 'SELECT s.name FROM @s AS s UNION SELECT name FROM users;'
  At : @s
  a value made of column name of a relation slot and of something else is not supported yet
  $ check 'SELECT COALESCE(s.name, 1) FROM @s AS s;'
  At : @s
  a value made of column name of a relation slot and of something else is not supported yet
  $ check 'SELECT COUNT(1) FROM @a AS a JOIN @b AS b ON a.name = b.name;'
  At : @b
  several relation slots in one statement are not supported yet

A column referenced without a table must not be a column of the relation chosen, such relations are not offered:

  $ printf 'SELECT s.name, msg FROM logs JOIN @s AS s ON s.id IS NOT NULL;\n' > q.sql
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

Only the OCaml generators support relation slots:

  $ printf 'SELECT s.name FROM @s AS s;\n' > q.sql
  $ for g in xml cxx java csharp; do sqlgg -no-header -gen none ddl.sql -gen $g q.sql 2>&1 >/dev/null | grep exception | sed 's/^Fatal error: exception //'; done
  Failure("relation slot @s is supported only by the OCaml generators, not by xml")
  Failure("relation slot @s is supported only by the OCaml generators, not by cxx")
  Failure("relation slot @s is supported only by the OCaml generators, not by java")
  Failure("relation slot @s is supported only by the OCaml generators, not by csharp")

Relation names that are not plain identifiers are quoted for the dialect, quotes inside them are doubled:

  $ printf 'CREATE TABLE `odd``name` (id INT NOT NULL);\nCREATE TABLE `order` (id INT NOT NULL);\n' > quoted.sql
  $ printf 'SELECT s.id FROM @s AS s;\n' > q.sql
  $ sqlgg -no-header -gen none quoted.sql -gen caml q.sql | grep -o 'sql = ".*' | sort -u
  sql = "`odd``name`" }
  sql = "`order`" }
  $ sqlgg -no-header -dialect sqlite -gen none quoted.sql -gen caml q.sql | grep -o 'sql = ".*' | sort -u
  sql = "\"odd`name\"" }
  sql = "\"order\"" }
