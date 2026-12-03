---
sidebar_position: 13
title: Source Parameters
description: Choose a table or reusable query in FROM / JOIN at runtime, type-safely
---

# Source Parameters

:::caution Experimental
Source parameters are currently supported **only in OCaml** (`-gen caml` / `-gen caml_io`).
:::

A source parameter is a `@name` in `FROM` or `JOIN` (`FROM @source AS s`). It picks the table or [reusable query](./cte.md#reusable-queries) at runtime. sqlgg checks every loaded relation against the query and generates a typed value for each candidate.

## Basic Usage

```sql
CREATE TABLE events (id INT NOT NULL, created_at DATETIME NOT NULL);
CREATE TABLE events_archive (id INT NOT NULL, created_at DATETIME NOT NULL);
CREATE TABLE logs (msg TEXT NOT NULL);

-- @count_rows
SELECT COUNT(1) AS n FROM @source AS s;

-- @recent_events
SELECT s.id, s.created_at FROM @source AS s WHERE s.created_at > @since;
```

`count_rows` uses no columns of `s`, so all three tables fit. `recent_events` needs `id` and `created_at`, so `logs` is skipped:

```ocaml
let n = Db.Count_rows.select db ~source:Db.Count_rows.Source.table_logs

(* Pick live vs archive at runtime *)
let source =
  match target with
  | `Live -> Db.Recent_events.Source.table_events
  | `Archive -> Db.Recent_events.Source.table_events_archive

let rows = Db.Recent_events.List.select db ~source ~since (fun ~id ~created_at -> id, created_at)
```

## Different Column Types & Nullability

When candidates disagree on a column's type or nullability, the generated record is parameterized by that type and carries the reader/binder for it:

```sql
CREATE TABLE users (id INT NOT NULL, name TEXT);
CREATE TABLE drafts (id INT, name TEXT NOT NULL);
CREATE TABLE external (id TEXT NOT NULL, name TEXT);

-- @list_ids
SELECT s.id FROM @source AS s;

-- @count_by_id
SELECT COUNT(1) AS n FROM @source AS s WHERE s.id = @id;
```

```ocaml
(* list_ids: result type follows the chosen table *)
let _ : int64 list        = Db.List_ids.List.select db ~source:Db.List_ids.Source.table_users    (fun ~id -> id)
let _ : int64 option list = Db.List_ids.List.select db ~source:Db.List_ids.Source.table_drafts   (fun ~id -> id)
let _ : string list       = Db.List_ids.List.select db ~source:Db.List_ids.Source.table_external (fun ~id -> id)

(* count_by_id: ~id takes the type of the chosen table's id *)
let n1 = Db.Count_by_id.select db ~source:Db.Count_by_id.Source.table_users ~id:7L
let n2 = Db.Count_by_id.select db ~source:Db.Count_by_id.Source.table_external ~id:"ext-1"

(* compile error: external.id is TEXT, not INT *)
let _  = Db.Count_by_id.select db ~source:Db.Count_by_id.Source.table_external ~id:7L
```

## Custom Codecs (`module=`)

Column [`module=`](./metadata.md#modulename), `get_column=`, and `set_param=` annotations carry through per candidate:

```sql
CREATE TABLE users (
  -- [sqlgg] module=User_id
  id INT NOT NULL
);
CREATE TABLE orders (
  -- [sqlgg] module=Order_id
  id INT NOT NULL
);

-- @count_by_id
SELECT COUNT(1) AS n FROM @source AS s WHERE s.id = @id;
```

```ocaml
let n = Db.Count_by_id.select db ~source:Db.Count_by_id.Source.table_users ~id:user_id

(* compile error: expected User_id.t, got Order_id.t *)
let _ = Db.Count_by_id.select db ~source:Db.Count_by_id.Source.table_users ~id:order_id
```

## Reusable Queries as Candidates

Any loaded [`include: reuse`](./cte.md#reusable-queries) query that fits becomes a `query_<name>` candidate. Its parameters are passed to the candidate builder, not to `select`:

```sql
CREATE TABLE users (id INT NOT NULL, status TEXT NOT NULL);
CREATE TABLE archived (id INT NOT NULL, status TEXT NOT NULL);

-- @active_users | include: reuse
SELECT id, status FROM users WHERE status = @status;

-- @pick
SELECT s.id FROM @src AS s WHERE s.id > @after;
```

```ocaml
open Db.Pick

let () = select db ~src:Src.table_archived ~after:5L callback
let () = select db ~src:(Src.query_active_users ~status:"on") ~after:5L callback
```

The query is inlined as a parenthesized subquery and its parameters are bound in SQL order (including PostgreSQL `$1, $2, ...` numbering). Only reusable queries with plain named parameters (including enums and codecs) are offered; queries with `subst`, `dynamic_select`, choices, lists, duplicate column names, or source parameters are skipped.

## Multiple Source Parameters, Self-Joins & Subqueries

Different source parameters are chosen independently. When their columns are compared or combined, both candidates share a phantom SQL-kind parameter so incompatible pairs are rejected at compile time:

```sql
CREATE TABLE users (id INT NOT NULL, parent_id INT);
CREATE TABLE teams (id INT NOT NULL, parent_id INT);
CREATE TABLE tags  (id TEXT NOT NULL, parent_id TEXT);

-- @pair
SELECT COUNT(1) AS n FROM @left_src AS l JOIN @right_src AS r ON l.id = r.id;

-- same source parameter twice = one argument
-- @tree
SELECT c.id FROM @src AS c JOIN @src AS p ON c.parent_id = p.id;

-- source parameter columns track through subqueries, derived tables, and CTEs
-- @in_subquery
SELECT COUNT(1) AS n FROM @a AS a WHERE a.id IN (SELECT b.id FROM @b AS b);
```

```ocaml
(* ok: both INT *)
let n = Db.Pair.select db ~left_src:Db.Pair.Left_src.table_users ~right_src:Db.Pair.Right_src.table_teams

(* compile error: [ `Int ] vs [ `Text ] *)
let _ = Db.Pair.select db ~left_src:Db.Pair.Left_src.table_users ~right_src:Db.Pair.Right_src.table_tags

(* self-join takes one ~src argument *)
let () = Db.Tree.select db ~src:Db.Tree.Src.table_tags (fun ~id -> print_endline id)
```

## Limitations

- Alias required, no column aliases (`FROM @source AS s`), and columns must be qualified with the alias (`s.id`).
- No `SELECT *`, `s.*`, `NATURAL JOIN`, or `JOIN ... USING` in a `FROM` with a source parameter.
- `SELECT` only; not supported in recursive CTEs, `dynamic_select`, `[%sql]`, or `WITH x AS &query` when `&query` has a source parameter.
- Cannot appear inside a choice (`@c { ... }`), optional block (`{ ... }?`), or left side of `(...) IN @tuples`.
- Expressions like `s.id + 1.5` only accept relations whose column already has the resulting type (no implicit widening from `INT`).
- A source parameter cannot share its name with a value parameter or a choice; OCaml keywords or clashes with `List`/`Fold`/`Single`/`subst` are respelled (`@type` → `~type_` / `Type_`, `@list` → `List0`).
- `IN @list` and unnamed `?` parameters must have the same type and setter across all candidates.
- A table is skipped if it has a column colliding with an unqualified column referenced from another table in the same `SELECT`.
- Two fitting candidates whose names map to the same OCaml identifier (`a-b` and `a_b` → `table_a_b`) are rejected.
- Table names are emitted quoted in lower case, so mixed-case names won't match on case-sensitive databases.
