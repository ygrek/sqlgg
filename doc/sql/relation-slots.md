---
sidebar_position: 13
title: Relation Slots
description: Choose the table or reusable query of FROM / JOIN at runtime, type-safely
---

# Relation Slots

A relation slot leaves the relation of a `FROM` or `JOIN` open. sqlgg finds every
loaded table and [reusable query](./cte.md#reusable-queries) that fits the query and
generates one value per candidate. The caller picks one of these values, never a
table name string.

```sql
CREATE TABLE users (id INT NOT NULL, name TEXT);
CREATE TABLE drafts (id INT, name TEXT NOT NULL);
CREATE TABLE logs (msg TEXT NOT NULL);

-- @count_from
SELECT COUNT(1) AS n FROM @source AS source;
```

```ocaml
module Count_from : sig
  module Source : sig
    type t = { sql : string; count : int; set : T.params -> unit }
    val table_users : t
    val table_drafts : t
    val table_logs : t
  end
  val select : [> `RO ] T.connection -> source:Source.t -> T.Types.Int.t
end

let n = Count_from.select db ~source:Count_from.Source.table_drafts
```

A relation is a record, as a column of a [dynamic select](./dynamic-select.md) is: the SQL
of the relation and the parameters of its own. Input that names a relation must be parsed by
the application into its own choice and mapped to one of the generated values.

The argument and the module are named after the slot. A name OCaml would not accept
is respelled: `@type` gives `~type_` and `Type_`, `@Src` gives `~src` and `Src`, and
`@list` gives `~list` and `List0`, because the module of the statement has a `List` already. The
parameters of a reusable query label the arguments of its value the same way.

OCaml only, for now. Other generators reject a statement with a relation slot.

## Which relations fit

The statement is typed once, with the columns of the slot left open: `source.id` is a column
of whatever relation is chosen. What the statement does with these columns is what it asks of
the relation, and every loaded relation that meets it is offered:

- it has the columns referenced through the alias of the slot;
- a column compared with something (`source.id > 5`, `source.id = other.id`) is comparable with it;
- a column that makes a value together with something else (`source.id + 1`,
  `COALESCE(source.name, 'x')`, a `CASE` branch, a `UNION` column) is of the type of that value:
  `source.id + 1.5` does not accept a relation where `id` is an integer;
- it has no column named as a column the statement references without a table.

## Types that depend on the choice

When the type of a result column or of a parameter depends on the chosen relation,
the record tells how to read or bind it, and that type is its parameter:

```sql
-- @select_id
SELECT source.id FROM @source AS source;
```

```ocaml
module Source : sig
  type 'i0 t = { sql : string; count : int; set : T.params -> unit; get_0 : T.row -> int -> 'i0 }
  val table_users : T.Types.Int.t t
  val table_drafts : T.Types.Int.t option t
end
val select : [> `RO ] T.connection -> source:'i0 Source.t -> (id:'i0 -> unit) -> unit
```

`logs` has no `id` and is not offered. A parameter compared with such a column
gets the same type: `WHERE source.id = @id` makes `~id` of type `'i0`.

A column with [`module=`](./metadata.md#modulename) gives the type of its module: with
`users.id` of `User_id` and `orders.id` of `Order_id` the values are
`table_users : User_id.t t` and `table_orders : Order_id.t t`, so an id of one table is not
accepted for the other. A codec given by `get_column=` or `set_param=` gives the type it reads or takes.

## Reusable queries

A reusable query is a candidate too. Its parameters belong to its value, not to the
outer function:

```sql
-- @active_users | include: reuse
SELECT id, status FROM users WHERE status = @status;

-- @pick
SELECT s.id FROM @src AS s WHERE s.id > @after;
```

```ocaml
Pick.select db ~src:(Pick.Src.query_active_users ~status:"on") ~after:5L callback
```

The relation is inserted as a parenthesized subquery and its values are bound in
the order of the final SQL. PostgreSQL placeholders (`$1`, `$2`, ...) are numbered
after the relation is chosen.

Only reusable queries with plain named parameters of built-in types or of a `module=`
type are offered; those using `subst`, `dynamic_select`, choices, lists, enums or a codec
given without `module=` are not, nor is a query naming two of its columns the same.

## Several slots

Different names are chosen independently. When the query relates their columns,
the SQL kind of those columns is a parameter the two records share, so incompatible relations do not
type-check together:

```sql
-- @pair
SELECT COUNT(1) AS n FROM @left_src AS l JOIN @right_src AS r ON l.id = r.id;
```

```ocaml
val select : [> `RO ] T.connection -> left_src:'i0 Left_src.t -> right_src:'i0 Right_src.t -> T.Types.Int.t
(* Left_src.table_users : [ `Int ] Left_src.t, Right_src.table_tags : [ `Text ] Right_src.t *)
```

The same name used twice is a single choice (`FROM @src AS child JOIN @src AS parent`).
A slot may appear in a subquery, including a correlated one, in a derived table and in a CTE.
A column of a slot returned from there is still a column of the slot:

```sql
-- a and b share the SQL kind of id
SELECT COUNT(1) AS n FROM @a AS a WHERE a.id IN (SELECT b.id FROM @b AS b);
SELECT COUNT(1) AS n FROM @a AS a WHERE EXISTS (SELECT 1 FROM @b AS b WHERE b.id = a.id);
```

The check is conservative: two columns must have the same SQL kind, even where SQL
would convert between them, and an expression mixing columns of two slots
(`l.a + r.b`) is only accepted when both sides agree on its type.

## Restrictions

- an alias is required: `FROM @source AS source`;
- columns of a slot are referenced through its alias;
- `SELECT *` and `alias.*` over a slot, `NATURAL JOIN` and `JOIN ... USING` with a slot
  are rejected;
- relation slots are rejected in recursive CTEs, in statements other than `SELECT`,
  and together with `dynamic_select`;
- a slot name cannot also be used as a parameter or choice;
- a slot cannot be inside a choice (`@c { A { ... } | B { ... } }`) or an optional part (`{ ... }?`):
  the relation is an argument of the whole statement;
- inline SQL (`[%sql]`) rejects a statement with a relation slot;
- a reusable query that has a relation slot cannot be used as a CTE (`WITH x AS &query`);
- a type that depends on the relation chosen has to be a result column or a named
  parameter: `IN @list` over a column typed differently by two relations and
  unnamed `?` parameters in that position are rejected;
- the chosen table is written into the SQL quoted and in lower case, the way sqlgg
  stores identifiers: on a case-sensitive database a table whose real name has
  upper-case letters is not found.
