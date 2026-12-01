`-line-directives` emits `# <line> "<file.sql>"` directives in OCaml output,
mapping each query execution call to its statement start and each user codec
call to its parameter or column line; function `let`s and the rest keep `.ml`
line numbers so Merlin go-to-definition still finds the `.ml`.

Start with the smallest possible file, and look at the whole thing.

  $ grep -n '' one.sql
  1:CREATE TABLE t (id INT NOT NULL);
  2:
  3:-- @erase
  4:DELETE FROM t WHERE id = @id;

Off by default, the output is exactly what it always was:

  $ sqlgg -no-header -gen caml one.sql
  module Sqlgg (T : Sqlgg_traits.M) = struct
  
    module IO = Sqlgg_io.Blocking
  
    let create_t db  =
      T.execute_unprepared db (Sqlgg_traits.Query.make ~filename:"one.sql" ~sql:("CREATE TABLE t (id INT NOT NULL)") ~name:"create_t" ~kind:Sqlgg_traits.Query.(Create "t") ())
  
    let erase db ~id =
      let set_params stmt =
        let p = T.start_params stmt (1) in
        T.set_param_Int p id;
        T.finish_params p
      in
      T.execute db (Sqlgg_traits.Query.make ~filename:"one.sql" ~sql:("DELETE FROM t WHERE id = @id") ~name:"erase" ~kind:Sqlgg_traits.Query.(Delete ["t"]) ()) set_params
  
  end (* module Sqlgg *)

On, each query execution call gets the first line of its statement (skipping
leading `-- @name` comments), while `let` headers keep `<input>.ml` numbering:

  $ sqlgg -no-header -gen caml -line-directives one.sql
  module Sqlgg (T : Sqlgg_traits.M) = struct
  
    module IO = Sqlgg_io.Blocking
  
    let create_t db  =
  # 1 "one.sql"
      T.execute_unprepared db (Sqlgg_traits.Query.make ~filename:"one.sql" ~sql:("CREATE TABLE t (id INT NOT NULL)") ~name:"create_t" ~kind:Sqlgg_traits.Query.(Create "t") ())
  
  # 10 "one.sql.ml"
    let erase db ~id =
      let set_params stmt =
        let p = T.start_params stmt (1) in
        T.set_param_Int p id;
        T.finish_params p
      in
  # 4 "one.sql"
      T.execute db (Sqlgg_traits.Query.make ~filename:"one.sql" ~sql:("DELETE FROM t WHERE id = @id") ~name:"erase" ~kind:Sqlgg_traits.Query.(Delete ["t"]) ()) set_params
  
  # 20 "one.sql.ml"
  end (* module Sqlgg *)

No generator other than caml/caml_io emits anything, with or without the flag:

  $ for g in cxx java xml csharp json; do
  >   sqlgg -no-header -line-directives -gen $g one.sql | grep -c '^# ' || true
  > done
  0
  0
  0
  0
  0

Stdin requires `-line-directives-file`, even alongside named inputs:

  $ sqlgg -gen caml -line-directives - < one.sql
  -line-directives with input from stdin requires -line-directives-file
  [1]
  $ sqlgg -gen none one.sql -gen caml -line-directives - < queries.sql
  -line-directives with input from stdin requires -line-directives-file
  [1]

Stdin must also start with a line directive naming its SQL file:

  $ sqlgg -gen caml -line-directives -line-directives-file sql_t.ml - < one.sql
  -line-directives with stdin requires a leading `# 1 "queries.sql"` directive
  [1]

Generators without line directives accept stdin as is:

  $ sqlgg -no-header -gen xml -line-directives -line-directives-file sql_t.ml - < one.sql | head -n 1
  <?xml version="1.0"?>

A leading `# 1 "<file.sql>"` directive maps preprocessed stdin back to its source:

  $ (echo '# 1 "one.sql"'; sed 's/@id/@key/' one.sql) \
  >   | sqlgg -no-header -gen caml -line-directives -line-directives-file sql_t.ml - | grep -A 1 '^# '
  # 1 "one.sql"
      T.execute_unprepared db (Sqlgg_traits.Query.make ~sql:("CREATE TABLE t (id INT NOT NULL)") ~name:"create_t" ~kind:Sqlgg_traits.Query.(Create "t") ())
  --
  # 10 "sql_t.ml"
    let erase db ~key =
  --
  # 4 "one.sql"
      T.execute db (Sqlgg_traits.Query.make ~sql:("DELETE FROM t WHERE id = @key") ~name:"erase" ~kind:Sqlgg_traits.Query.(Delete ["t"]) ()) set_params
  --
  # 20 "sql_t.ml"
  end (* module Sqlgg *)

`-line-directives-file` names the generated file explicitly, for build rules
whose target is not `<input>.ml`:

  $ sqlgg -no-header -gen caml -line-directives -line-directives-file sql_t.ml one.sql | grep '\.ml"'
  # 10 "sql_t.ml"
  # 20 "sql_t.ml"

Passing `-line-directives-file` without `-line-directives` is rejected:

  $ sqlgg -gen caml -line-directives-file sql_t.ml one.sql
  -line-directives-file requires -line-directives
  [1]

Several input files go into one generated module, so there is no single
`<input>.ml` to hand numbering back to and the generated file has to be named:

  $ sqlgg -gen caml -line-directives one.sql queries.sql
  -line-directives with several input files requires -line-directives-file
  [1]
  $ sqlgg -no-header -gen caml -line-directives -line-directives-file all.ml one.sql queries.sql | grep -o '"[^"]*\.ml"' | sort -u
  "all.ml"

Source paths are kept as passed to sqlgg, so that two inputs with the same
basename stay apart and a diagnostic can be resolved from the build workspace:

  $ mkdir -p dir-a dir-b
  $ echo 'CREATE TABLE first_table (id INT NOT NULL);' > dir-a/shared.sql
  $ echo 'CREATE TABLE second_table (id INT NOT NULL);' > dir-b/shared.sql
  $ sqlgg -no-header -gen caml -line-directives -line-directives-file build/all.ml dir-a/shared.sql dir-b/shared.sql
  module Sqlgg (T : Sqlgg_traits.M) = struct
  
    module IO = Sqlgg_io.Blocking
  
    let create_first_table db  =
  # 1 "dir-a/shared.sql"
      T.execute_unprepared db (Sqlgg_traits.Query.make ~filename:"shared.sql" ~sql:("CREATE TABLE first_table (id INT NOT NULL)") ~name:"create_first_table" ~kind:Sqlgg_traits.Query.(Create "first_table") ())
  
  # 10 "build/all.ml"
    let create_second_table db  =
  # 1 "dir-b/shared.sql"
      T.execute_unprepared db (Sqlgg_traits.Query.make ~filename:"shared.sql" ~sql:("CREATE TABLE second_table (id INT NOT NULL)") ~name:"create_second_table" ~kind:Sqlgg_traits.Query.(Create "second_table") ())
  
  # 15 "build/all.ml"
  end (* module Sqlgg *)

The default name of the generated file keeps the directory of its input too:

  $ sqlgg -no-header -gen caml -line-directives dir-a/shared.sql
  module Sqlgg (T : Sqlgg_traits.M) = struct
  
    module IO = Sqlgg_io.Blocking
  
    let create_first_table db  =
  # 1 "dir-a/shared.sql"
      T.execute_unprepared db (Sqlgg_traits.Query.make ~filename:"shared.sql" ~sql:("CREATE TABLE first_table (id INT NOT NULL)") ~name:"create_first_table" ~kind:Sqlgg_traits.Query.(Create "first_table") ())
  
  # 10 "dir-a/shared.sql.ml"
  end (* module Sqlgg *)

Dune's `copy_files#` starts the copy with a line directive of its own, naming
the file it was copied from. sqlgg follows it, so an error is reported against
the original and not against the copy in the build directory:

  $ cat > copied.sql <<'SQL'
  > # 1 "backend/shared/original.sql"
  > CREATE TABLE copied (
  >   -- [sqlgg] module=Fun
  >   id INT NOT NULL
  > );
  > -- @erase_copied
  > DELETE FROM copied WHERE id = @id;
  > SQL
  $ sqlgg -no-header -gen caml -line-directives copied.sql > copied.ml
  $ ocamlfind ocamlc -package sqlgg.traits,sqlgg -c copied.ml
  File "backend/shared/original.sql", line 6, characters 27-40:
  Error: Unbound value Fun.set_param
  [2]

A directive holds until the next one. Only a `#` that starts a line is one,
anywhere else it is an ordinary comment:

  $ cat > spliced.sql <<'SQL'
  > # 1 "a.sql"
  > CREATE TABLE spliced (id INT NOT NULL); # 90 "not-a-directive.sql"
  > DELETE FROM spliced;
  > # 40 "b.sql"
  > DROP TABLE spliced;
  > SQL
  $ sqlgg -no-header -gen caml -line-directives spliced.sql
  module Sqlgg (T : Sqlgg_traits.M) = struct
  
    module IO = Sqlgg_io.Blocking
  
    let create_spliced db  =
  # 1 "a.sql"
      T.execute_unprepared db (Sqlgg_traits.Query.make ~filename:"spliced.sql" ~sql:("CREATE TABLE spliced (id INT NOT NULL)") ~name:"create_spliced" ~kind:Sqlgg_traits.Query.(Create "spliced") ())
  
  # 10 "spliced.sql.ml"
    let delete_spliced_1 db  =
  # 2 "a.sql"
      T.execute_unprepared db (Sqlgg_traits.Query.make ~filename:"spliced.sql" ~sql:("DELETE FROM spliced") ~name:"delete_spliced_1" ~kind:Sqlgg_traits.Query.(Delete ["spliced"]) ())
  
  # 15 "spliced.sql.ml"
    let drop_spliced db  =
  # 40 "b.sql"
      T.execute_unprepared db (Sqlgg_traits.Query.make ~filename:"spliced.sql" ~sql:("DROP TABLE spliced") ~name:"drop_spliced" ~kind:Sqlgg_traits.Query.(Drop "spliced") ())
  
  # 20 "spliced.sql.ml"
  end (* module Sqlgg *)

Multi-line queries and `module Single` without user codecs:

  $ grep -n '' queries.sql
  1:CREATE TABLE person (
  2:  id INT NOT NULL,
  3:  name TEXT NOT NULL
  4:);
  5:
  6:-- @count_persons
  7:SELECT count(*) FROM person;
  8:
  9:-- @rename
  10:UPDATE person
  11:   SET name = @name
  12: WHERE id = @id;
  13:
  14:-- @erase
  15:DELETE FROM person WHERE id = @id;
  $ sqlgg -no-header -gen caml -line-directives queries.sql > out.ml
  $ cat out.ml
  module Sqlgg (T : Sqlgg_traits.M) = struct
  
    module IO = Sqlgg_io.Blocking
  
    let create_person db  =
  # 1 "queries.sql"
      T.execute_unprepared db (Sqlgg_traits.Query.make ~filename:"queries.sql" ~sql:("CREATE TABLE person (\n\
    id INT NOT NULL,\n\
    name TEXT NOT NULL\n\
  )") ~name:"create_person" ~kind:Sqlgg_traits.Query.(Create "person") ())
  
  # 13 "queries.sql.ml"
    let count_persons db  =
      let get_row stmt =
        (T.get_column_Int stmt 0)
      in
  # 7 "queries.sql"
      T.select_one db (Sqlgg_traits.Query.make ~filename:"queries.sql" ~sql:("SELECT count(*) FROM person") ~name:"count_persons" ~kind:Sqlgg_traits.Query.(Select One) ()) T.no_params get_row
  
  # 21 "queries.sql.ml"
    let rename db ~name ~id =
      let set_params stmt =
        let p = T.start_params stmt (2) in
        T.set_param_Text p name;
        T.set_param_Int p id;
        T.finish_params p
      in
  # 10 "queries.sql"
      T.execute db (Sqlgg_traits.Query.make ~filename:"queries.sql" ~sql:("UPDATE person\n\
     SET name = @name\n\
   WHERE id = @id") ~name:"rename" ~kind:Sqlgg_traits.Query.(Update (Some "person")) ()) set_params
  
  # 34 "queries.sql.ml"
    let erase db ~id =
      let set_params stmt =
        let p = T.start_params stmt (1) in
        T.set_param_Int p id;
        T.finish_params p
      in
  # 15 "queries.sql"
      T.execute db (Sqlgg_traits.Query.make ~filename:"queries.sql" ~sql:("DELETE FROM person WHERE id = @id") ~name:"erase" ~kind:Sqlgg_traits.Query.(Delete ["person"]) ()) set_params
  
  # 44 "queries.sql.ml"
    module Single = struct
      let count_persons db  callback =
        let invoke_callback stmt =
          callback
            ~r:(T.get_column_Int stmt 0)
        in
  # 7 "queries.sql"
        T.select_one db (Sqlgg_traits.Query.make ~filename:"queries.sql" ~sql:("SELECT count(*) FROM person") ~name:"count_persons" ~kind:Sqlgg_traits.Query.(Select One) ()) T.no_params invoke_callback
  
  # 54 "queries.sql.ml"
    end (* module Single *)
  end (* module Sqlgg *)
  $ ocamlfind ocamlc -package sqlgg.traits,sqlgg -c out.ml

Dynamic selects are generated through their own path -- a per-query column
module plus its `select` -- and get the same treatment:

  $ grep -n '' dyn.sql
  1:CREATE TABLE items (id INT NOT NULL PRIMARY KEY, name TEXT NULL);
  2:
  3:-- [sqlgg] dynamic_select=true
  4:-- @pick
  5:SELECT id, name
  6:  FROM items
  7: WHERE id = @id;
  $ sqlgg -no-header -gen caml -line-directives dyn.sql > dyn.ml
  $ cat dyn.ml
  module Sqlgg (T : Sqlgg_traits.M) = struct
  
    module IO = Sqlgg_io.Blocking
    module Pick = struct
      type brand
      include Sqlgg_scope.Make (struct type nonrec brand = brand type row = T.row type params = T.params end)
      module Cols = struct
        let id : _ t =
          {
            set = (fun _p -> ());
            read = (fun row idx -> (T.get_column_Int row idx, idx + 1));
            column = ("id");
            count = 0;
            deps = [];
          }
        let name : _ t =
          {
            set = (fun _p -> ());
            read = (fun row idx -> (T.get_column_Text_nullable row idx, idx + 1));
            column = ("name");
            count = 0;
            deps = [];
          }
      end
      include Cols
      let cols = object
        method id = Cols.id
        method name = Cols.name
      end
  
      let select db (col : _ t) ~id =
        let set_params stmt =
          let p = T.start_params stmt (1 + col.count) in
          col.set p;
          T.set_param_Int p id;
          T.finish_params p
        in
  # 5 "dyn.sql"
        T.select_one_maybe db
  # 41 "dyn.sql.ml"
        (Sqlgg_traits.Query.make ~filename:"dyn.sql" ~sql:("SELECT " ^ col.column ^ "\n\
    FROM items\n\
   WHERE id = @id") ~name:"pick" ~kind:Sqlgg_traits.Query.(Select Zero_one) ())
        set_params (fun row -> let (__sqlgg_r_col, __sqlgg_idx_after_col) = col.read row 0 in (__sqlgg_r_col))
  
    end
  
  
    let create_items db  =
  # 1 "dyn.sql"
      T.execute_unprepared db (Sqlgg_traits.Query.make ~filename:"dyn.sql" ~sql:("CREATE TABLE items (id INT NOT NULL PRIMARY KEY, name TEXT NULL)") ~name:"create_items" ~kind:Sqlgg_traits.Query.(Create "items") ())
  
  # 54 "dyn.sql.ml"
    module Single = struct
    end (* module Single *)
  end (* module Sqlgg *)
  $ ocamlfind ocamlc -package sqlgg.traits,sqlgg -c dyn.ml

A user codec call maps to its parameter line (`@bad` on line 12, not `UPDATE` on line 9):

  $ grep -n '' long.sql
  1:CREATE TABLE wide (
  2:  c1 INT NOT NULL, c2 INT NOT NULL, c3 INT NOT NULL, c4 INT NOT NULL,
  3:  c5 INT NOT NULL, c6 INT NOT NULL, c7 INT NOT NULL, c8 INT NOT NULL,
  4:  -- [sqlgg] module=Fun
  5:  bad INT NOT NULL
  6:);
  7:
  8:-- @big
  9:UPDATE wide
  10:   SET c1 = @p1, c2 = @p2, c3 = @p3, c4 = @p4,
  11:       c5 = @p5, c6 = @p6, c7 = @p7, c8 = @p8
  12: WHERE bad = @bad;
  13:
  14:-- @after
  15:DELETE FROM wide;
  $ sqlgg -no-header -gen caml -line-directives long.sql > long.ml
  $ cat long.ml
  module Sqlgg (T : Sqlgg_traits.M) = struct
  
    module IO = Sqlgg_io.Blocking
  
    let create_wide db  =
  # 1 "long.sql"
      T.execute_unprepared db (Sqlgg_traits.Query.make ~filename:"long.sql" ~sql:("CREATE TABLE wide (\n\
    c1 INT NOT NULL, c2 INT NOT NULL, c3 INT NOT NULL, c4 INT NOT NULL,\n\
    c5 INT NOT NULL, c6 INT NOT NULL, c7 INT NOT NULL, c8 INT NOT NULL,\n\
      bad INT NOT NULL\n\
  )") ~name:"create_wide" ~kind:Sqlgg_traits.Query.(Create "wide") ())
  
  # 14 "long.sql.ml"
    let big db ~p1 ~p2 ~p3 ~p4 ~p5 ~p6 ~p7 ~p8 ~bad =
      let set_params stmt =
        let p = T.start_params stmt (9) in
        T.set_param_Int p p1;
        T.set_param_Int p p2;
        T.set_param_Int p p3;
        T.set_param_Int p p4;
        T.set_param_Int p p5;
        T.set_param_Int p p6;
        T.set_param_Int p p7;
        T.set_param_Int p p8;
  # 12 "long.sql"
        T.set_param_int64 p (Fun.set_param bad);
  # 28 "long.sql.ml"
        T.finish_params p
      in
  # 9 "long.sql"
      T.execute db (Sqlgg_traits.Query.make ~filename:"long.sql" ~sql:("UPDATE wide\n\
     SET c1 = @p1, c2 = @p2, c3 = @p3, c4 = @p4,\n\
         c5 = @p5, c6 = @p6, c7 = @p7, c8 = @p8\n\
   WHERE bad = @bad") ~name:"big" ~kind:Sqlgg_traits.Query.(Update (Some "wide")) ()) set_params
  
  # 37 "long.sql.ml"
    let after db  =
  # 15 "long.sql"
      T.execute_unprepared db (Sqlgg_traits.Query.make ~filename:"long.sql" ~sql:("DELETE FROM wide") ~name:"after" ~kind:Sqlgg_traits.Query.(Delete ["wide"]) ())
  
  # 42 "long.sql.ml"
  end (* module Sqlgg *)

The error points at line 12 (`characters` still refer to the generated `.ml` line):

  $ ocamlfind ocamlc -package sqlgg.traits,sqlgg -c long.ml
  File "long.sql", line 12, characters 27-40:
  Error: Unbound value Fun.set_param
  [2]

Without the flag the same error is reported against the generated file, as before:

  $ sqlgg -no-header -gen caml long.sql > long_plain.ml
  $ ocamlfind ocamlc -package sqlgg.traits,sqlgg -c long_plain.ml
  File "long_plain.ml", line 23, characters 27-40:
  23 |       T.set_param_int64 p (Fun.set_param bad);
                                  ^^^^^^^^^^^^^
  Error: Unbound value Fun.set_param
  [2]

Other user codec sites (`grep -B 1` shows the preceding directive):
- `(id, plain) IN @pairs` and `id IN @ids` share one `let __sqlgg_literal_0` at `@pairs` (line 12)
- parameters after a multi-line comment: `@note` (20), `@id` (21)
- `include=reuse` query: `&one_acc` (28), `&some_accs` (44)
- result column: its own line, static (`id` on 10, `x.id` on 29, `y.id` on 45) or `dynamic_select` (`note` on 35):

  $ grep -n '' codecs.sql
  1:CREATE TABLE acc (
  2:  -- [sqlgg] module=Acc_id
  3:  id INT NOT NULL PRIMARY KEY,
  4:  -- [sqlgg] module=Note
  5:  note TEXT NULL,
  6:  plain INT NOT NULL
  7:);
  8:
  9:-- @by_ids
  10:SELECT id, plain
  11:  FROM acc
  12: WHERE (id, plain) IN @pairs
  13:   AND id IN @ids;
  14:
  15:-- @set_note
  16:UPDATE acc
  17:   SET plain = @plain,
  18:       /* a comment
  19:          over two lines */
  20:       note = @note
  21: WHERE id = @id;
  22:
  23:-- [sqlgg] include=reuse
  24:-- @one_acc
  25:SELECT id FROM acc WHERE id = @some_id;
  26:
  27:-- @from_shared
  28:WITH x AS &one_acc
  29:SELECT x.id
  30:  FROM x;
  31:
  32:-- [sqlgg] dynamic_select=true
  33:-- @pick
  34:SELECT plain,
  35:       note
  36:  FROM acc
  37: WHERE id = @id;
  38:
  39:-- [sqlgg] include=reuse
  40:-- @some_accs
  41:SELECT id FROM acc WHERE id IN @acc_ids;
  42:
  43:-- @from_shared_in
  44:WITH y AS &some_accs
  45:SELECT y.id
  46:  FROM y;
  $ sqlgg -no-header -gen caml -line-directives codecs.sql > codecs.ml
  $ sed '/^  module Single = struct/,$d' codecs.ml | grep -B 1 -E '(Acc_id|Note)\.'
  # 35 "codecs.sql"
            read = (fun row idx -> (Note.get_column_nullable (T.get_column_string_nullable row idx), idx + 1));
  --
  # 37 "codecs.sql"
          T.set_param_int64 p (Acc_id.set_param id);
  --
  # 12 "codecs.sql"
      let __sqlgg_literal_0 = (fun v -> T.Types.Int.int64_to_literal (Acc_id.set_param v)) in
  --
  # 10 "codecs.sql"
          ~id:(Acc_id.get_column (T.get_column_int64 stmt 0))
  --
  # 20 "codecs.sql"
        begin match note with None -> T.set_param_null p | Some note -> T.set_param_string p (Note.set_param note); end;
  # 21 "codecs.sql"
        T.set_param_int64 p (Acc_id.set_param id);
  --
  # 29 "codecs.sql"
          ~id:(Acc_id.get_column (T.get_column_int64 stmt 0))
  --
  # 28 "codecs.sql"
        T.set_param_int64 p (Acc_id.set_param some_id);
  --
  # 44 "codecs.sql"
      let __sqlgg_literal_0 = (fun v -> T.Types.Int.int64_to_literal (Acc_id.set_param v)) in
  --
  # 45 "codecs.sql"
          ~id:(Acc_id.get_column (T.get_column_int64 stmt 0))
  $ cat > acc_id.ml <<'ML'
  > let get_column (id : int64) = id
  > let set_param id = id
  > ML
  $ cat > note.ml <<'ML'
  > let get_column_nullable (note : string option) = note
  > let set_param (note : string) = note
  > ML
  $ ocamlfind ocamlc -package sqlgg.traits,sqlgg -c acc_id.ml note.ml codecs.ml

Module-level `let`s keep `.ml` locations so Merlin `locate` finds them:

  $ ocamlc -dparsetree codecs.ml 2>&1 | grep -A 4 'Pstr_value' | grep 'Ppat_var' | grep '\.sql\[' || echo none
  none

Without directives and `__sqlgg_literal_*` bindings, the output matches plain `-gen caml`:

  $ grep -v -e '^# ' -e 'let __sqlgg_literal_' codecs.ml \
  >   | sed 's/__sqlgg_literal_0/(fun v -> T.Types.Int.int64_to_literal (Acc_id.set_param v))/g' > codecs_unmapped.ml
  $ sqlgg -no-header -gen caml codecs.sql | cmp - codecs_unmapped.ml

A result column with a user codec maps to its own line of the SELECT list. A
directive maps a whole line, so `get_row` puts every column on a line of its
own once one of them has a codec, like `invoke_callback` always does. `*`
stands for every column it expands to, and a compound select reports the
columns of its first SELECT:

  $ grep -n '' columns.sql
  1:-- @row_by_id
  2:SELECT plain,
  3:       id,
  4:       note
  5:  FROM acc
  6: WHERE id = @id;
  7:
  8:-- @listed
  9:SELECT a.plain,
  10:       a.id AS acc_id,
  11:       a.note
  12:  FROM acc a;
  13:
  14:-- @everything
  15:SELECT
  16:  *
  17:  FROM acc;
  18:
  19:-- @united
  20:SELECT plain,
  21:       note
  22:  FROM acc
  23: UNION
  24:SELECT plain,
  25:       note
  26:  FROM acc;
  $ sqlgg -no-header -open codecs.sql -gen caml -line-directives columns.sql > columns.ml
  $ sed '/^  module Single = struct/,$d' columns.ml
  module Sqlgg (T : Sqlgg_traits.M) = struct
  
    module IO = Sqlgg_io.Blocking
  
    let row_by_id db ~id =
      let get_row stmt =
        (T.get_column_Int stmt 0),
  # 3 "columns.sql"
        (Acc_id.get_column (T.get_column_int64 stmt 1)),
  # 4 "columns.sql"
        (Note.get_column_nullable (T.get_column_string_nullable stmt 2))
  # 13 "columns.sql.ml"
      in
      let set_params stmt =
        let p = T.start_params stmt (1) in
  # 6 "columns.sql"
        T.set_param_int64 p (Acc_id.set_param id);
  # 19 "columns.sql.ml"
        T.finish_params p
      in
  # 2 "columns.sql"
      T.select_one_maybe db (Sqlgg_traits.Query.make ~filename:"columns.sql" ~sql:("SELECT plain,\n\
         id,\n\
         note\n\
    FROM acc\n\
   WHERE id = @id") ~name:"row_by_id" ~kind:Sqlgg_traits.Query.(Select Zero_one) ()) set_params get_row
  
  # 29 "columns.sql.ml"
    let listed db  callback =
      let invoke_callback stmt =
        callback
          ~plain:(T.get_column_Int stmt 0)
  # 10 "columns.sql"
          ~acc_id:(Acc_id.get_column (T.get_column_int64 stmt 1))
  # 11 "columns.sql"
          ~note:(Note.get_column_nullable (T.get_column_string_nullable stmt 2))
  # 38 "columns.sql.ml"
      in
  # 9 "columns.sql"
      T.select db (Sqlgg_traits.Query.make ~filename:"columns.sql" ~sql:("SELECT a.plain,\n\
         a.id AS acc_id,\n\
         a.note\n\
    FROM acc a") ~name:"listed" ~kind:Sqlgg_traits.Query.(Select Nat) ()) T.no_params invoke_callback
  
  # 46 "columns.sql.ml"
    let everything db  callback =
      let invoke_callback stmt =
        callback
  # 16 "columns.sql"
          ~id:(Acc_id.get_column (T.get_column_int64 stmt 0))
  # 16 "columns.sql"
          ~note:(Note.get_column_nullable (T.get_column_string_nullable stmt 1))
  # 54 "columns.sql.ml"
          ~plain:(T.get_column_Int stmt 2)
      in
  # 15 "columns.sql"
      T.select db (Sqlgg_traits.Query.make ~filename:"columns.sql" ~sql:("SELECT\n\
    *\n\
    FROM acc") ~name:"everything" ~kind:Sqlgg_traits.Query.(Select Nat) ()) T.no_params invoke_callback
  
  # 62 "columns.sql.ml"
    let united db  callback =
      let invoke_callback stmt =
        callback
          ~plain:(T.get_column_Int stmt 0)
  # 21 "columns.sql"
          ~note:(Note.get_column_nullable (T.get_column_string_nullable stmt 1))
  # 69 "columns.sql.ml"
      in
  # 20 "columns.sql"
      T.select db (Sqlgg_traits.Query.make ~filename:"columns.sql" ~sql:("SELECT plain,\n\
         note\n\
    FROM acc\n\
   UNION\n\
  SELECT plain,\n\
         note\n\
    FROM acc") ~name:"united" ~kind:Sqlgg_traits.Query.(Select Nat) ()) T.no_params invoke_callback
  
  # 80 "columns.sql.ml"
  $ ocamlfind ocamlc -package sqlgg.traits,sqlgg -c columns.ml

`*` of a `dynamic_select` does the same:

  $ cat > star.sql <<'SQL'
  > -- [sqlgg] dynamic_select=true
  > -- @pick_any
  > SELECT
  >   *
  >   FROM acc;
  > SQL
  $ sqlgg -no-header -open codecs.sql -gen caml -line-directives star.sql | grep -B 1 -E '(Acc_id|Note)\.'
  # 4 "star.sql"
            read = (fun row idx -> (Acc_id.get_column (T.get_column_int64 row idx), idx + 1));
  --
  # 4 "star.sql"
            read = (fun row idx -> (Note.get_column_nullable (T.get_column_string_nullable row idx), idx + 1));

Missing column codec in `dynamic_select` is reported on the column's line:

  $ echo 'let set_param (note : string) = note' > note.ml
  $ ocamlfind ocamlc -package sqlgg.traits,sqlgg -c note.ml codecs.ml
  File "codecs.sql", line 35, characters 34-58:
  Error: Unbound value Note.get_column_nullable
  [2]

So is one of a static column (`note` on line 4, not `SELECT` on line 2):

  $ ocamlfind ocamlc -package sqlgg.traits,sqlgg -c columns.ml
  File "columns.sql", line 4, characters 7-31:
  Error: Unbound value Note.get_column_nullable
  [2]

Missing literal codec in `IN @ids` is reported on the parameter's line:

  $ cat > literal.sql <<'SQL'
  > CREATE TABLE tag (
  >   -- [sqlgg] module=Tag
  >   id INT NOT NULL
  > );
  > 
  > -- @tagged
  > SELECT 1
  >   FROM tag
  >  WHERE id > 0
  >    AND id IN @ids;
  > SQL
  $ sqlgg -no-header -gen caml -line-directives literal.sql > literal.ml
  $ echo 'let get_column (id : int64) = id' > tag.ml
  $ ocamlfind ocamlc -package sqlgg.traits,sqlgg -c tag.ml literal.ml
  File "literal.sql", line 10, characters 68-81:
  Error: Unbound value Tag.set_param
  [2]

Migrations: `apply_*` and `revert_*` come from two separate SQL blocks and are
mapped onto their own, here lines 3 and 5 of extends.sql:

  $ grep -n '' extends.sql
  1:-- [sqlgg] manual
  2:-- [sqlgg] id=20260609000000
  3:ALTER TABLE users
  4:  RENAME COLUMN email TO email_address;
  5:ALTER TABLE users
  6:  RENAME COLUMN email_address TO email;
`-migrate` reads several SQL files, so it needs `-line-directives-file` too:

  $ sqlgg -dialect mysql -migrate -gen caml -line-directives -initial initial.sql -target target.sql
  -line-directives with -migrate requires -line-directives-file
  [1]
  $ mkdir -p migration-source
  $ cp extends.sql migration-source/extends.sql
  $ sqlgg -no-header -dialect mysql -migrate -now 20260101000000 -gen caml -name migrations \
  >   -line-directives -line-directives-file migrations.ml \
  >   -initial initial.sql -extends migration-source/extends.sql -target target.sql
  module Migrations (T : Sqlgg_traits.M_io) = struct
  
    module IO = T.IO
  
    let apply_alter_users_0 db  =
  # 3 "migration-source/extends.sql"
      T.execute_unprepared db (Sqlgg_traits.Query.make ~sql:("ALTER TABLE users\n\
    RENAME COLUMN email TO email_address") ~name:"apply_alter_users_0" ~kind:Sqlgg_traits.Query.Other ())
  
  # 11 "migrations.ml"
    let revert_alter_users_0 db  =
  # 5 "migration-source/extends.sql"
      T.execute_unprepared db (Sqlgg_traits.Query.make ~sql:("ALTER TABLE users\n\
    RENAME COLUMN email_address TO email") ~name:"revert_alter_users_0" ~kind:Sqlgg_traits.Query.Other ())
  
  # 17 "migrations.ml"
    let migrations = [
      ("alter_users_0", apply_alter_users_0, revert_alter_users_0);
    ]
  
  end (* module Migrations *)
  nothing new to migrate; regenerated code from 1 recorded migration(s)

A `down` given inline as a property has no SQL block of its own, so `revert_*`
is mapped onto the line of the `up` it belongs to:

  $ cat > inline_down.sql <<'SQL'
  > -- [sqlgg] manual
  > -- [sqlgg] id=20260609000000
  > -- [sqlgg] down="ALTER TABLE users RENAME COLUMN email_address TO email"
  > ALTER TABLE users
  >   RENAME COLUMN email TO email_address;
  > SQL
  $ sqlgg -no-header -dialect mysql -migrate -now 20260101000000 -gen caml -name migrations \
  >   -line-directives -line-directives-file migrations.ml \
  >   -initial initial.sql -extends inline_down.sql -target target.sql 2> /dev/null \
  >   | grep -A 1 -E 'let (apply|revert)_'
    let apply_alter_users_0 db  =
  # 4 "inline_down.sql"
  --
    let revert_alter_users_0 db  =
  # 4 "inline_down.sql"

`sqlgg migrations generate --line-directives` attributes each generated or
manual step to its own SQL file and uses the `--output` path when handing
line numbering back to the generated module, so it cannot write to stdout:

  $ sqlgg migrations generate --dialect mysql --lang ocaml \
  >   --migrations migrations.sql --schema target.sql --module Migrations --line-directives
  sqlgg migrations: --line-directives requires --output
  [2]

  $ cat > target_more.sql <<'SQL'
  > CREATE TABLE users (
  >   id INT NOT NULL PRIMARY KEY,
  >   email_address VARCHAR(255) NOT NULL,
  >   bio TEXT NULL
  > );
  > SQL
  $ mkdir -p sub
  $ sqlgg migrations generate --dialect mysql --lang ocaml \
  >   --initial initial.sql --manual extends.sql --migrations migrations.sql \
  >   --schema target_more.sql --module Migrations --now 20260701000000 \
  >   --output sub/mig.ml --line-directives
  appended 1 migration(s) to migrations.sql (id 20260701000000_alter_users_add_col_bio_change_col_email_address_add_pk)
  $ grep -n '' migrations.sql
  1:-- [sqlgg] generated
  2:-- [sqlgg] id=20260701000000_alter_users_add_col_bio_change_col_email_address_add_pk
  3:ALTER TABLE `users` ADD COLUMN `bio` TEXT NULL, CHANGE COLUMN `email_address` `email_address` VARCHAR(255) NOT NULL, ADD PRIMARY KEY (`id`);
  4:ALTER TABLE `users` DROP COLUMN `bio`, CHANGE COLUMN `email_address` `email_address` TEXT NOT NULL, DROP PRIMARY KEY;
  $ nl -ba sub/mig.ml
       1	(* DO NOT EDIT MANUALLY *)
       2	(*  *)
       3	(* generated by sqlgg *)
       4	
       5	module Migrations (T : Sqlgg_traits.M_io) = struct
       6	
       7	
       8	  let apply_alter_users_0 db  =
       9	# 3 "extends.sql"
      10	    T.execute_unprepared db (Sqlgg_traits.Query.make ~sql:("ALTER TABLE users\n\
      11	  RENAME COLUMN email TO email_address") ~name:"apply_alter_users_0" ~kind:Sqlgg_traits.Query.Other ())
      12	
      13	# 14 "sub/mig.ml"
      14	  let revert_alter_users_0 db  =
      15	# 5 "extends.sql"
      16	    T.execute_unprepared db (Sqlgg_traits.Query.make ~sql:("ALTER TABLE users\n\
      17	  RENAME COLUMN email_address TO email") ~name:"revert_alter_users_0" ~kind:Sqlgg_traits.Query.Other ())
      18	
      19	# 20 "sub/mig.ml"
      20	  let apply_20260701000000_alter_users_add_col_bio_change_col_email_address_add_pk db  =
      21	# 3 "migrations.sql"
      22	    T.execute_unprepared db (Sqlgg_traits.Query.make ~sql:("ALTER TABLE `users` ADD COLUMN `bio` TEXT NULL, CHANGE COLUMN `email_address` `email_address` VARCHAR(255) NOT NULL, ADD PRIMARY KEY (`id`)") ~name:"apply_20260701000000_alter_users_add_col_bio_change_col_email_address_add_pk" ~kind:Sqlgg_traits.Query.Other ())
      23	
      24	# 25 "sub/mig.ml"
      25	  let revert_20260701000000_alter_users_add_col_bio_change_col_email_address_add_pk db  =
      26	# 4 "migrations.sql"
      27	    T.execute_unprepared db (Sqlgg_traits.Query.make ~sql:("ALTER TABLE `users` DROP COLUMN `bio`, CHANGE COLUMN `email_address` `email_address` TEXT NOT NULL, DROP PRIMARY KEY") ~name:"revert_20260701000000_alter_users_add_col_bio_change_col_email_address_add_pk" ~kind:Sqlgg_traits.Query.Other ())
      28	
      29	# 30 "sub/mig.ml"
      30	  let baseline = None
      31	
      32	  let migration_plan :
      33	      ([ `WR ] T.connection -> T.execute_response T.IO.future)
      34	      Sqlgg_migrations.Migration.t
      35	      list =
      36	    [
      37	      Sqlgg_migrations.Migration.reversible
      38	        (Sqlgg_migrations.Migration_id.parse_generated ~id:"20260609000000")
      39	        ~apply:apply_alter_users_0
      40	        ~revert:revert_alter_users_0;
      41	      Sqlgg_migrations.Migration.reversible
      42	        (Sqlgg_migrations.Migration_id.parse_generated ~id:"20260701000000_alter_users_add_col_bio_change_col_email_address_add_pk")
      43	        ~apply:apply_20260701000000_alter_users_add_col_bio_change_col_email_address_add_pk
      44	        ~revert:revert_20260701000000_alter_users_add_col_bio_change_col_email_address_add_pk;
      45	    ]
      46	
      47	end (* module Migrations *)
  $ ocamlfind ocamlc -package sqlgg.traits,sqlgg.migrations -I sub -c sub/mig.ml

A migration log can be read from its source path and written to a separate
build target. Both migration CLIs keep the source untouched and attribute the
generated migration to the source path:

  $ sqlgg -dialect mysql -migrate -gen caml -migrations-output orphan.sql \
  >   -initial initial.sql -target initial.sql
  -migrations-output requires -migrations-file
  [1]

  $ mkdir legacy-output
  $ sqlgg -no-header -dialect mysql -migrate -now 20260702000000 -gen caml_io -name Migrations \
  >   -line-directives -line-directives-file legacy-output/migrations.ml.check \
  >   -initial initial.sql -migrations-file legacy-output/migrations.sql \
  >   -migrations-output legacy-output/migrations.sql.check -target target.sql \
  >   > legacy-output/migrations.ml.check 2> /dev/null
  $ test ! -e legacy-output/migrations.sql && echo source-untouched
  source-untouched
  $ cat legacy-output/migrations.sql.check
  -- [sqlgg] generated
  -- [sqlgg] id=20260702000000_alter_users_drop_col_email_add_col_email_address
  ALTER TABLE `users` DROP COLUMN `email`, ADD COLUMN `email_address` TEXT NOT NULL;
  ALTER TABLE `users` DROP COLUMN `email_address`, ADD COLUMN `email` TEXT NOT NULL;
  $ cat legacy-output/migrations.ml.check
  module Migrations (T : Sqlgg_traits.M_io) = struct
  
    module IO = T.IO
  
    let apply_20260702000000_alter_users_drop_col_email_add_col_email_address db  =
  # 3 "legacy-output/migrations.sql"
      T.execute_unprepared db (Sqlgg_traits.Query.make ~sql:("ALTER TABLE `users` DROP COLUMN `email`, ADD COLUMN `email_address` TEXT NOT NULL") ~name:"apply_20260702000000_alter_users_drop_col_email_add_col_email_address" ~kind:Sqlgg_traits.Query.Other ())
  
  # 10 "legacy-output/migrations.ml.check"
    let revert_20260702000000_alter_users_drop_col_email_add_col_email_address db  =
  # 4 "legacy-output/migrations.sql"
      T.execute_unprepared db (Sqlgg_traits.Query.make ~sql:("ALTER TABLE `users` DROP COLUMN `email_address`, ADD COLUMN `email` TEXT NOT NULL") ~name:"revert_20260702000000_alter_users_drop_col_email_add_col_email_address" ~kind:Sqlgg_traits.Query.Other ())
  
  # 15 "legacy-output/migrations.ml.check"
    let migrations = [
      ("20260702000000_alter_users_drop_col_email_add_col_email_address", apply_20260702000000_alter_users_drop_col_email_add_col_email_address, revert_20260702000000_alter_users_drop_col_email_add_col_email_address);
    ]
  
  end (* module Migrations *)
  $ cp legacy-output/migrations.sql.check legacy-output/migrations.sql
  $ sqlgg -no-header -dialect mysql -migrate -gen caml_io -name Migrations \
  >   -initial initial.sql -migrations-file legacy-output/migrations.sql \
  >   -migrations-output legacy-output/migrations-again.sql.check -target target.sql \
  >   > /dev/null 2> /dev/null
  $ cmp legacy-output/migrations.sql legacy-output/migrations-again.sql.check \
  >   && echo unchanged-log-copied
  unchanged-log-copied

  $ mkdir command-output
  $ sqlgg migrations generate --dialect mysql --lang ocaml --module Migrations \
  >   --line-directives --output command-output/migrations.ml.check \
  >   --initial initial.sql --migrations command-output/migrations.sql \
  >   --migrations-output command-output/migrations.sql.check --schema target.sql \
  >   --now 20260702000000 --ddl-as-migration 2> /dev/null
  $ test ! -e command-output/migrations.sql && echo source-untouched
  source-untouched
  $ cat command-output/migrations.sql.check
  -- [sqlgg] generated
  -- [sqlgg] id=20260702000000_alter_users_drop_col_email_add_col_email_address
  ALTER TABLE `users` DROP COLUMN `email`, ADD COLUMN `email_address` TEXT NOT NULL;
  ALTER TABLE `users` DROP COLUMN `email_address`, ADD COLUMN `email` TEXT NOT NULL;
  $ cat command-output/migrations.ml.check
  (* DO NOT EDIT MANUALLY *)
  (*  *)
  (* generated by sqlgg *)
  
  module Migrations (T : Sqlgg_traits.M_io) = struct
  
  
    let apply_20260702000000_alter_users_drop_col_email_add_col_email_address db  =
  # 3 "command-output/migrations.sql"
      T.execute_unprepared db (Sqlgg_traits.Query.make ~sql:("ALTER TABLE `users` DROP COLUMN `email`, ADD COLUMN `email_address` TEXT NOT NULL") ~name:"apply_20260702000000_alter_users_drop_col_email_add_col_email_address" ~kind:Sqlgg_traits.Query.Other ())
  
  # 13 "command-output/migrations.ml.check"
    let revert_20260702000000_alter_users_drop_col_email_add_col_email_address db  =
  # 4 "command-output/migrations.sql"
      T.execute_unprepared db (Sqlgg_traits.Query.make ~sql:("ALTER TABLE `users` DROP COLUMN `email_address`, ADD COLUMN `email` TEXT NOT NULL") ~name:"revert_20260702000000_alter_users_drop_col_email_add_col_email_address" ~kind:Sqlgg_traits.Query.Other ())
  
  # 18 "command-output/migrations.ml.check"
    let baseline = None
  
    let migration_plan :
        ([ `WR ] T.connection -> T.execute_response T.IO.future)
        Sqlgg_migrations.Migration.t
        list =
      [
        Sqlgg_migrations.Migration.reversible
          (Sqlgg_migrations.Migration_id.parse_generated ~id:"20260702000000_alter_users_drop_col_email_add_col_email_address")
          ~apply:apply_20260702000000_alter_users_drop_col_email_add_col_email_address
          ~revert:revert_20260702000000_alter_users_drop_col_email_add_col_email_address;
      ]
  
  end (* module Migrations *)
