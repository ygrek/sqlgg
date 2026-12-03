---
sidebar_position: 13
title: Relation Slots
description: Choose the table of FROM / JOIN at runtime, type-safely
---

# Relation Slots

A relation slot leaves the relation of a `FROM` or `JOIN` open. sqlgg finds every
loaded table that fits the query and generates one value per candidate. The caller
picks one of these values, never a table name string.

```sql
CREATE TABLE users (id INT NOT NULL, name TEXT);
CREATE TABLE drafts (id INT NOT NULL, name TEXT, title TEXT NOT NULL);
CREATE TABLE logs (msg TEXT NOT NULL);

-- @count_from
SELECT COUNT(1) AS n FROM @source AS source;
```

```ocaml
module Count_from : sig
  module Source : sig
    type t = { sql : string }
    val table_users : t
    val table_drafts : t
    val table_logs : t
  end
  val select : [> `RO ] T.connection -> source:Source.t -> T.Types.Int.t
end

let n = Count_from.select db ~source:Count_from.Source.table_drafts
```

A relation is a record of its SQL. Input that names a relation must be parsed by
the application into its own choice and mapped to one of the generated values.

The argument and the module are named after the slot. A name OCaml would not accept
is respelled: `@type` gives `~type_` and `Type_`, `@Src` gives `~src` and `Src`, and
`@list` gives `~list` and `List0`, because the module of the statement has a `List` already.

OCaml only, for now. Other generators reject a statement with a relation slot.

## Which relations fit

The statement is typed once, with the columns of the slot left open: `source.id` is a column
of whatever relation is chosen. What the statement does with these columns is what it asks of
the relation, and every loaded table that meets it is offered:

- it has the columns referenced through the alias of the slot;
- a column compared with something (`source.id > 5`, `source.id = other.id`) is comparable with it;
- it has no column named as a column the statement references without a table.

```sql
-- @select_id
SELECT source.id FROM @source AS source WHERE source.id > @min;
```

`logs` has no `id` and is not offered: `Select_id.Source` has `table_users` and `table_drafts`.

The same name used twice is a single choice (`FROM @src AS child JOIN @src AS parent`).
A slot may appear in a subquery, including a correlated one, in a derived table and in a CTE.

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
- the types of the result columns and of the parameters have to be the same whatever
  relation is chosen: `SELECT source.id` is rejected when `id` is `INT` in one of the
  tables that fit and `TEXT`, or nullable, in another;
- a column of a slot cannot make a value together with something else (`source.id + 1`,
  `COALESCE(source.name, 'x')`, a `CASE` branch, a `UNION` column);
- a statement has one slot;
- the chosen table is written into the SQL quoted and in lower case, the way sqlgg
  stores identifiers: on a case-sensitive database a table whose real name has
  upper-case letters is not found.
