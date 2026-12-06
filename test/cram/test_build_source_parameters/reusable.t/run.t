Reusable SELECTs are candidates too. Their own parameters belong to the builder,
not to the outer function. Candidates using subst or choices are not offered.

  $ . ../clients.sh
  $ generate reusable.sql > reusable.ml
  $ run_clients reusable run filtered
  $ source_parameter_ocamlc -i reusable.ml | sed -n '/module Pick :/,/module Fold/p'
        module Pick :
          sig
            module Sqlgg_source_parameter_src :
              sig
                type t = { sql : string; count : int; set : T.params -> unit; }
                val table_users : t
                val table_archived : t
                val query_active_users : status:T.Types.Text.t -> t
                val query_recent_users :
                  min_id:T.Types.Int.t -> excluded:T.Types.Text.t -> t
              end
            val select :
              [> `RO ] T.connection ->
              before:T.Types.Any.t ->
              src:Sqlgg_source_parameter_src.t ->
              after:T.Types.Int.t ->
              (before:T.Types.Any.t -> id:T.Types.Int.t -> unit) -> unit
            module Fold :

Values are bound in the order of the final SQL, the relation's own ones included:

  $ grep -E '^===|\[SQL\]' run.out
  === table ===
  [SQL] SELECT 'b' AS before, s.id FROM `archived` AS s WHERE s.id > 5
  === reusable query with one parameter ===
  [SQL] SELECT 'b' AS before, s.id FROM (SELECT id, status FROM users WHERE status = 'on') AS s WHERE s.id > 5
  === reusable query with two parameters ===
  [SQL] SELECT 'b' AS before, s.id FROM (SELECT id, status FROM users WHERE id > 10 AND status <> 'off') AS s WHERE s.id > 5

Two occurrences of the same source parameter use one OCaml argument and both bind its parameters:

  $ grep '^\[SQL\]' filtered.out | tr -s ' '
  [SQL] SELECT 'b' AS before, s.id FROM (SELECT id, status FROM users WHERE status = 'on') AS s JOIN users AS u ON u.id = 7 JOIN (SELECT id, status FROM users WHERE status = 'on') AS p ON p.id = s.id WHERE ( s.id >= 1 ) AND ( s.status = 'outer' ) AND s.id < 5
  [SQL] SELECT 'b' AS before, s.id FROM (SELECT id, status FROM users WHERE status = 'on') AS s JOIN users AS u ON u.id = 7 JOIN (SELECT id, status FROM users WHERE status = 'on') AS p ON p.id = s.id WHERE TRUE AND ( TRUE ) AND s.id < 5

PostgreSQL placeholders are numbered after the relation is chosen:

  $ generate -params postgresql -dialect postgresql reusable.sql > reusable.ml
  $ grep -c 'let __sqlgg_postgresql_numbered ' reusable.ml
  1
  $ run_clients reusable run filtered
  $ grep -E '^===|PREPARE' run.out
  === table ===
  [MOCK] PREPARE[1]: SELECT $1 AS before, s.id FROM "archived" AS s WHERE s.id > $2
  === reusable query with one parameter ===
  [MOCK] PREPARE[2]: SELECT $1 AS before, s.id FROM (SELECT id, status FROM users WHERE status = $2) AS s WHERE s.id > $3
  === reusable query with two parameters ===
  [MOCK] PREPARE[3]: SELECT $1 AS before, s.id FROM (SELECT id, status FROM users WHERE id > $2 AND status <> $3) AS s WHERE s.id > $4

Only the selected optional/choice branches contribute placeholders:

  $ grep PREPARE filtered.out | tr -s ' '
  [MOCK] PREPARE[1]: SELECT $1 AS before, s.id FROM (SELECT id, status FROM users WHERE status = $2) AS s JOIN users AS u ON u.id = $3 JOIN (SELECT id, status FROM users WHERE status = $4) AS p ON p.id = s.id WHERE ( s.id >= $5 ) AND ( s.status = $6 ) AND s.id < $7
  [MOCK] PREPARE[2]: SELECT $1 AS before, s.id FROM (SELECT id, status FROM users WHERE status = $2) AS s JOIN users AS u ON u.id = $3 JOIN (SELECT id, status FROM users WHERE status = $4) AS p ON p.id = s.id WHERE TRUE AND ( TRUE ) AND s.id < $5
