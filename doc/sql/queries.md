---
sidebar_position: 2
title: Queries
description: SELECT, INSERT, UPDATE, DELETE statements in sqlgg
---

# Queries

## Overview

DML (Data Manipulation Language) and DQL (Data Query Language) statements in sqlgg generate typed functions for database operations. sqlgg analyzes your queries against the schema defined in DDL to automatically infer:

- **Parameter types** — from usage context
- **Return types** — from SELECT column lists and nullability
- **Function signatures** — complete types for type-safe database access

## Function Naming

All statements can be annotated with function names:

```sql
-- @function_name
SELECT/INSERT/UPDATE/DELETE statement
```

Function names are auto-generated if no annotation is provided.

## SELECT

```sql
CREATE TABLE users (
    id INTEGER PRIMARY KEY,
    name TEXT NOT NULL,
    email TEXT,
    age INTEGER
);

-- @get_all_users
SELECT name, email, age FROM users;
```

**Inferred types:**
- `name`: Text (strict)
- `email`: Text (nullable)
- `age`: Int (nullable)

### Key-based cardinality inference

SQLgg can infer that a query returns at most one row across a chain of
`INNER JOIN` or `LEFT JOIN` operations. The `WHERE` clause must fix a whole
`PRIMARY KEY` or `UNIQUE` key of the base table, and each `ON` clause must
bind a whole key of the joined table to values fixed for the current left row.

```sql
CREATE TABLE profiles (user_id INTEGER PRIMARY KEY, bio TEXT NOT NULL);

-- @find_user
SELECT u.id, p.bio
FROM users u
LEFT JOIN profiles p ON p.user_id = u.id
WHERE u.id = @id;
```

With the OCaml MariaDB driver this produces `(int64 * string option) option`.
The outer `None` means the user was not found. The inner `None` means the
user exists but has no profile. Without uniqueness on `profiles.user_id`,
SQLgg produces a list: a foreign key or a non-unique index is not enough.
For a composite key, binding just some of its columns is not enough either.

A key part is bound only when the database compares it in the key's own type,
collation and time zone, so that the key index tells apart every row the
comparison could match. Integer, text, binary, `UUID` and boolean keys are bound
by a parameter or a literal of their type, and an integer, binary or `UUID` key
also by a column of the same type from a table joined earlier. Two text columns
bind only in PostgreSQL and SQLite, and only without an explicit `COLLATE`; in
SQLite no column of the pair may declare one. A `DATE` or `DATETIME` key (any
datetime in SQLite) is bound by a parameter, a string or a datetime literal; a PostgreSQL
`TIMESTAMP` key only by a string literal, since a timestamptz value would map
two local times in a DST gap to one instant. Other keys bind nothing: a MySQL or
TiDB `TIMESTAMP` compares in session local time, where a DST fold gives two
instants one time; a `DECIMAL` may meet its value as a double; floating-point
types do not compare exactly, and PostgreSQL `int2`..`int8` parse as floats.
Expressions, enums, JSON and columns whose declared type is unknown bind nothing
either.

The upper bound is a proof, not an estimate; a list means SQLgg did not
prove the bound. In PostgreSQL an ordinary function call in the projection,
`GROUP BY`, or `ORDER BY` can return a set, so SQLgg uses a list unless
another construct such as `LIMIT 1` independently bounds the result.

## INSERT

```bnf
INSERT INTO table [(columns)] VALUES (values) [, (values) ...]
INSERT INTO table [(columns)] VALUES @list_param
INSERT INTO table SET column = value [, ...]
REPLACE INTO table [(columns)] VALUES (values)

-- conflict handling
  ON DUPLICATE KEY UPDATE column = value [, ...]
  ON CONFLICT (columns) DO UPDATE SET column = value [, ...]
  ON CONFLICT (columns) DO NOTHING
```

```sql
INSERT INTO users (name, email) VALUES (@name, @email);
INSERT INTO users (name, email) VALUES @values;  -- @values: (string * string option) list
INSERT INTO users SET name = @name, email = @email;
INSERT INTO users (id, name) VALUES (@id, @name) ON DUPLICATE KEY UPDATE name = @upd;
REPLACE INTO users (id, name) VALUES (@id, @name);
```

## UPDATE

```sql
-- Basic UPDATE
UPDATE users SET email = @new_email WHERE id = @user_id;

-- Multiple columns
UPDATE users SET name = @name, email = @email, age = @age WHERE id = @id;

-- UPDATE with JOIN (MySQL)
UPDATE users u
JOIN profiles p ON p.user_id = u.id
SET u.name = @name, p.bio = @bio
WHERE u.id = @id;

-- UPDATE with expressions
UPDATE users SET age = age + @increment WHERE id = @id;
```

## DELETE

```sql
-- Basic DELETE
DELETE FROM users WHERE id = @user_id;

-- DELETE with table name (MySQL)
DELETE users FROM users WHERE id = @id;

-- Multi-table DELETE (MySQL)
DELETE u, p
FROM users u
JOIN profiles p ON p.user_id = u.id
WHERE u.id = @id;

-- DELETE with JOIN
DELETE u
FROM users u
LEFT JOIN orders o ON o.user_id = u.id
WHERE o.id IS NULL;
```

## VALUES as Table Expression

`VALUES` can be used as a table in JOINs:

```sql
-- With typed parameter
SELECT entitlement, product_name
FROM products p
JOIN ( VALUES @values :: (Text, Int) ) AS x (product_name, entitlement)
ON p.name = x.product_name;
-- @values: (string * int) list

-- With literal ROW values
INSERT INTO entitlements (product_id, entitlement)
SELECT p.id, x.entitlement
FROM products p
JOIN ( VALUES ROW('a', 1), ROW('b', 2), ROW('c', 3) ) AS x (product_name, entitlement)
ON p.name = x.product_name;
```

