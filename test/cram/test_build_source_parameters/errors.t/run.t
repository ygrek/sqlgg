Uses of a source parameter that cannot be supported whatever relation is chosen:

  $ cat > ddl.sql <<'SQL'
  > CREATE TABLE users (id INT NOT NULL, name TEXT);
  > CREATE TABLE logs (id INT NOT NULL, msg TEXT);
  > SQL
  $ check() { printf '%s\n' "$1" > q.sql; sqlgg -no-header -gen none ddl.sql -gen caml q.sql 2>&1 >/dev/null | grep -E '^At|exception' | sed 's/^Fatal error: exception //'; }

  $ check 'SELECT COUNT(1) FROM @s;'
  At : @s
  Failure("source parameter @s requires an alias: FROM @s AS alias")
  $ check 'SELECT * FROM @s AS s;'
  At : *
  Failure("SELECT * cannot expand a source parameter, list the columns explicitly")
  $ check 'SELECT s.* FROM @s AS s;'
  At : s.*
  Failure("s.* cannot expand a source parameter, list the columns explicitly")
  $ check 'SELECT 1 FROM users u NATURAL JOIN @s AS s;'
  At : NATURAL JOIN @s AS s
  Failure("NATURAL JOIN and JOIN ... USING are not supported with source parameters, use ON")
  $ check 'SELECT 1 FROM users u JOIN @s AS s USING (id);'
  At :  JOIN @s AS s USING (id)
  Failure("NATURAL JOIN and JOIN ... USING are not supported with source parameters, use ON")
  $ check 'WITH RECURSIVE r AS (SELECT s.id FROM @s AS s) SELECT id FROM r;'
  At : @s
  Failure("source parameters are not supported inside recursive CTEs")
  $ check 'WITH RECURSIVE r AS (SELECT t.id FROM (WITH c AS (SELECT s.id FROM @s AS s) SELECT id FROM c) t) SELECT id FROM r;'
  At : @s
  Failure("source parameters are not supported inside recursive CTEs")
  $ check "UPDATE users u JOIN @s AS s ON s.id = u.id SET u.name = 'x';"
  At : @s
  Failure("source parameters are supported only in SELECT statements")
  $ check "$(printf -- '-- [sqlgg] dynamic_select=true\nSELECT s.id, s.name FROM @s AS s;')"
  Failure("source parameters cannot be combined with dynamic_select yet (at @s)")
  $ sqlgg -no-header -gen none ddl.sql -gen json q.sql | grep -oE '"Dynamic"|"source_parameters"'
  "Dynamic"
  "source_parameters"
  $ check 'SELECT name FROM @s AS s;'
  At : name
  Failure("column name of a source parameter must be qualified with its alias")
  $ check 'SELECT s.id FROM @s AS s WHERE s.id = @s;'
  At : @s
  Failure("parameter s is used both as a source parameter and as a value")
  $ check 'SELECT COUNT(1) FROM @s AS s WHERE (s.id, s.id) IN @s;'
  At : @s
  Failure("parameter s is used both as a source parameter and as a value")
  $ check 'SELECT COUNT(1) FROM @s AS s WHERE @s { A { s.id = 1 } | B { TRUE } };'
  At : @s { A { s.id = 1 } | B { TRUE } }
  Failure("parameter s is used both as a source parameter and as a choice")
  $ check 'SELECT s.id FROM @s AS s (a);'
  At : s
  Failure("column aliases are not supported for source parameters")

When no relation fits, the reasons are listed in declaration order:

  $ check 'SELECT s.nope FROM @s AS s;'
  At : @s
  Failure("no relation is compatible with source parameter @s\n  users: missing attribute : nope\n  logs: missing attribute : nope")

The OCaml generator only handles types that depend on the relation for result
columns and named scalar parameters:

  $ printf 'CREATE TABLE tags (id TEXT NOT NULL, name TEXT);\n' >> ddl.sql
  $ check 'SELECT COUNT(1) FROM @s AS s WHERE s.id IN @ids;'
  Failure("the type of the values of this list depends on a source parameter, not supported yet (at @ids)")
  $ check 'SELECT COUNT(1) FROM @s AS s WHERE s.id = ?;'
  Failure("name this parameter, its type depends on a source parameter (at ?)")

A statement is typed once, the columns of its source parameters left open, however many source parameters it has:
the same is rejected with one source parameter or with several:

  $ check 'SELECT COUNT(1) FROM (SELECT a.id FROM @a AS a WHERE (a.id, a.name) IN @pairs) t WHERE EXISTS (SELECT 1 FROM @b AS b WHERE b.id = t.id);'
  Failure("the type of the values of this list depends on a source parameter, not supported yet (at @pairs)")

The relation is an argument of the whole statement, a source parameter cannot be in a part of it that is there or not at runtime:

  $ check 'SELECT 1 FROM users u WHERE @c { A { EXISTS (SELECT 1 FROM @s AS s) } | B { TRUE } };'
  At : @s
  Failure("a source parameter cannot be inside a choice")
  $ check 'SELECT 1 FROM users u WHERE { u.id = @x AND EXISTS (SELECT 1 FROM @s AS s) }?;'
  At : @s
  Failure("a source parameter cannot be inside an optional part of the statement")

A reusable query naming two columns the same is not offered:

  $ printf -- '-- @twice | include: reuse\nSELECT id, name AS id FROM users;\n-- @pick\nSELECT s.nope FROM @s AS s;\n' > q.sql
  $ sqlgg -no-header -gen none ddl.sql -gen caml q.sql 2>&1 >/dev/null | grep -o '&twice: [a-z ]*'
  &twice: has several columns of one name

Only the OCaml generators support source parameters:

  $ printf 'SELECT s.id FROM @s AS s;\n' > q.sql
  $ for g in xml cxx java csharp; do sqlgg -no-header -gen none ddl.sql -gen $g q.sql 2>&1 >/dev/null | grep exception | sed 's/^Fatal error: exception //'; done
  Failure("source parameter @s is supported only by the OCaml generators, not by xml")
  Failure("source parameter @s is supported only by the OCaml generators, not by cxx")
  Failure("source parameter @s is supported only by the OCaml generators, not by java")
  Failure("source parameter @s is supported only by the OCaml generators, not by csharp")

  $ printf -- '-- @named\nSELECT s.id FROM @s AS s;\n' > q.sql
  $ sqlgg -gen none ddl.sql -gen cxx q.sql > rejected.out 2> rejected.err
  [2]
  $ test ! -s rejected.out
  $ grep -o 'source parameter @s in named.*not by cxx' rejected.err
  source parameter @s in named is supported only by the OCaml generators, not by cxx

Two sources can have the same generated name as long as they are not offered in the same source parameter:

  $ cat > collision.sql <<'SQL'
  > CREATE TABLE `a-b` (left_id INT NOT NULL);
  > CREATE TABLE a_b (right_id INT NOT NULL);
  > SQL
  $ printf 'SELECT COUNT(1) FROM @s AS s;\n' > q.sql
  $ for g in caml caml_io; do
  >   sqlgg -no-header -gen none collision.sql -gen "$g" q.sql > /dev/null 2> error
  >   printf '%s: %s\n' "$g" "$?"
  >   grep -o 'relation candidates .*for source parameter @s' error
  > done
  caml: 2
  relation candidates a-b and a_b both map to the generated name table_a_b for source parameter @s
  caml_io: 2
  relation candidates a-b and a_b both map to the generated name table_a_b for source parameter @s
  $ printf 'SELECT l.left_id, r.right_id FROM @left_src AS l, @right_src AS r;\n' > q.sql
  $ sqlgg -no-header -gen none collision.sql -gen caml q.sql | grep 'sql ='
            sql = ("`a-b`");
            sql = ("`a_b`");

Relation names that are not plain identifiers are quoted for the dialect, quotes inside them are doubled:

  $ printf 'CREATE TABLE `odd``name` (id INT NOT NULL);\nCREATE TABLE `order` (id INT NOT NULL);\n' > quoted.sql
  $ printf 'SELECT s.id FROM @s AS s;\n' > q.sql
  $ sqlgg -no-header -gen none quoted.sql -gen caml q.sql | grep -o 'sql = .*' | sort -u
  sql = ("`odd``name`");
  sql = ("`order`");
  $ sqlgg -no-header -dialect sqlite -gen none quoted.sql -gen caml q.sql | grep -o 'sql = .*' | sort -u
  sql = ("\"odd`name\"");
  sql = ("\"order\"");

Two enums are the same SQL kind for two source parameters only if they have the same values, however the values are spelled:

  $ printf "CREATE TABLE one (v ENUM('a_b','c') NOT NULL);\nCREATE TABLE two (v ENUM('a','b_c') NOT NULL);\n" > enums.sql
  $ printf 'SELECT COUNT(1) AS n FROM @l AS l JOIN @r AS r ON l.v = r.v;\n' > q.sql
  $ sqlgg -no-header -gen none enums.sql -gen caml q.sql | grep -o 'let table_[a-z]* : .*' | sort -u
  let table_one : [ `Enum_a_5fb__c ] t =
  let table_two : [ `Enum_a__b_5fc ] t =
