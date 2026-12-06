Two independently chosen relations joined by l.id = r.id share the SQL kind of
the joined columns as an index, so an INT relation cannot meet a TEXT one. No
pair of candidates is enumerated for that.

  $ . ../clients.sh
  $ generate multi.sql > multi.ml
  $ run_clients multi run
  $ source_parameter_ocamlc -i multi.ml > multi_api.txt
  $ sed -n '/module Pair/,/module Single/p' multi_api.txt
        module Pair :
          sig
            module Sqlgg_source_parameter_left_src :
              sig
                type 'i0 t = {
                  sql : string;
                  count : int;
                  set : T.params -> unit;
                }
                val table_users : [ `Int ] t
                val table_teams : [ `Int ] t
                val table_tags : [ `Text ] t
              end
            module Sqlgg_source_parameter_right_src :
              sig
                type 'i0 t = {
                  sql : string;
                  count : int;
                  set : T.params -> unit;
                }
                val table_users : [ `Int ] t
                val table_teams : [ `Int ] t
                val table_tags : [ `Text ] t
              end
            val select :
              [> `RO ] T.connection ->
              left_src:'i0 Sqlgg_source_parameter_left_src.t ->
              right_src:'i0 Sqlgg_source_parameter_right_src.t -> T.Types.Int.t
            module Single :

The same source parameter used twice is one choice; its column type is an index:

  $ sed -n '/module Tree/,/val select/p' multi_api.txt
        module Tree :
          sig
            module Sqlgg_source_parameter_src :
              sig
                type 'i0 t = {
                  sql : string;
                  count : int;
                  set : T.params -> unit;
                  get_0 : T.row -> int -> 'i0;
                }
                val table_users : T.Types.Int.t t
                val table_teams : T.Types.Int.t t
                val table_tags : T.Types.Text.t t
              end
            val select :

A source parameter inside a correlated subquery only accepts relations with the referenced column:

  $ sed -n '/module Active/,/val select/p' multi_api.txt
        module Active :
          sig
            module Sqlgg_source_parameter_ev :
              sig
                type t = { sql : string; count : int; set : T.params -> unit; }
                val table_events : t
              end
            val select :
  $ grep -E '^===|PREPARE' run.out
  === pair users teams ===
  [MOCK] PREPARE[1]: SELECT COUNT(1) AS n FROM `users` AS l JOIN `teams` AS r ON l.id = r.id
  === tree over tags ===
  [MOCK] PREPARE[2]: SELECT child.id FROM `tags` AS child JOIN `tags` AS parent ON child.parent_id = parent.id
  === correlated EXISTS ===
  [MOCK] PREPARE[3]: SELECT u.id FROM users AS u WHERE EXISTS (SELECT 1 FROM `events` AS e WHERE e.user_id = u.id)

An INT relation with a TEXT one does not compile:

  $ source_parameter_ocamlc -c incompatible.ml 2> error
  [2]
  $ grep -oF 'These two variant types have no intersection' error
  These two variant types have no intersection
