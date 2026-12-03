A relation slot accepts every loaded table that fits the query. A relation is a record of its SQL,
the relations of a slot are the values of a module named after the slot.

  $ sqlgg -no-header -gen caml -params unnamed -dialect mysql basic.sql > basic.ml
  $ cp ../../print_impl.ml .
  $ ocamlfind ocamlc -package sqlgg.traits -I . -c print_impl.ml
  $ ocamlfind ocamlc -package sqlgg.traits -I . -i basic.ml | sed -n '/module Count_from/,/module Single/p;/module Select_id/,/val select :/p;/module Count_by_id/,/source:/p'
        module Count_from :
          sig
            module Sqlgg_slot_source :
              sig
                type t = { sql : string; }
                val table_users : t
                val table_drafts : t
                val table_logs : t
              end
            val select :
              [> `RO ] T.connection ->
              source:Sqlgg_slot_source.t -> T.Types.Int.t
            module Single :
        module Select_id :
          sig
            module Sqlgg_slot_source :
              sig
                type t = { sql : string; }
                val table_users : t
                val table_drafts : t
              end
            val select :
        module Count_by_id :
          sig
            module Sqlgg_slot_source :
              sig
                type t = { sql : string; }
                val table_users : t
                val table_drafts : t
              end
            val select :
              [> `RO ] T.connection ->
              source:Sqlgg_slot_source.t -> id:T.Types.Int.t -> T.Types.Int.t
  $ ocamlfind ocamlc -package sqlgg.traits -I . -c basic.ml
  $ ocamlfind ocamlc -package unix,sqlgg.traits -I . -linkpkg -o run.exe basic.cmo print_impl.cmo run.ml
  $ ./run.exe | grep -E '^===|PREPARE|\[SQL\]|get_column'
  === count_from users ===
  [MOCK] PREPARE[1]: SELECT COUNT(1) AS n FROM `users` AS source
  [SQL] SELECT COUNT(1) AS n FROM `users` AS source
  [MOCK] get_column_Int[0] = 3
  === count_from logs ===
  [MOCK] PREPARE[2]: SELECT COUNT(1) AS n FROM `logs` AS source
  [SQL] SELECT COUNT(1) AS n FROM `logs` AS source
  [MOCK] get_column_Int[0] = 4
  === select_id drafts ===
  [MOCK] PREPARE[3]: SELECT source.id FROM `drafts` AS source
  [SQL] SELECT source.id FROM `drafts` AS source
  === select_id users, as a list ===
  [MOCK] PREPARE[4]: SELECT source.id FROM `users` AS source
  [SQL] SELECT source.id FROM `users` AS source
  === count_by_id users ===
  [MOCK] PREPARE[5]: SELECT COUNT(1) AS n FROM `users` AS source WHERE source.id = ?
  [SQL] SELECT COUNT(1) AS n FROM `users` AS source WHERE source.id = 7
  [MOCK] get_column_Int[0] = 1

A table that does not fit the statement is not among the relations of its slot
(the message is matched without colors and by the words every compiler version has):

  $ export OCAML_COLOR=never

  $ ocamlfind ocamlc -package sqlgg.traits -I . -c not_offered.ml 2>&1 | grep -o 'Unbound value Q.Count_by_id.Source.table_logs'
  Unbound value Q.Count_by_id.Source.table_logs

The IO flavour compiles as well:

  $ sqlgg -no-header -gen caml_io -params unnamed -dialect mysql basic.sql > basic_io.ml
  $ ocamlfind ocamlc -package sqlgg.traits -I . -c basic_io.ml
