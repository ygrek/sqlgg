A source parameter is an argument of the generated functions and a module next to them, both named
after the source parameter. A name OCaml does not accept is respelled: a keyword gets an underscore, the
argument starts with a lowercase letter, and a module named as another module of the statement
(Single, Fold, List) gets a number. The parameters of a reusable query label the arguments of its
builder the same way.

One statement for every source parameter name given:

  $ . ../clients.sh
  $ write_queries() {
  >   { cat ddl.sql
  >     for name in "$@"; do
  >       printf -- '-- @pick_%s\nSELECT s.id FROM @%s AS s WHERE s.id = @key AND s.status IN @statuses;\n' "$name" "$name"
  >     done
  >   } > q.sql
  > }

  $ write_queries src type Type Src list t string
  $ generate q.sql > q.ml
  $ grep -E '^  module Pick|^      let query_active|^    let select|^    module [A-Za-z0-9_]+ = Sqlgg_source_parameter' q.ml | sed -e 's/^ *//'
  module Pick_src = struct
  let query_active ~type_:__sqlgg_param_type ~p:__sqlgg_param_p : (_, _) t =
  let select db ~src:(__sqlgg_source_parameter_src : ('i0, 'i1) Sqlgg_source_parameter_src.t) ~key ~statuses callback =
  module Src = Sqlgg_source_parameter_src
  module Pick_type = struct
  let query_active ~type_:__sqlgg_param_type ~p:__sqlgg_param_p : (_, _) t =
  let select db ~type_:(__sqlgg_source_parameter_type : ('i0, 'i1) Sqlgg_source_parameter_type.t) ~key ~statuses callback =
  module Type_ = Sqlgg_source_parameter_type
  module Pick_Type = struct
  let query_active ~type_:__sqlgg_param_type ~p:__sqlgg_param_p : (_, _) t =
  let select db ~type_:(__sqlgg_source_parameter_Type : ('i0, 'i1) Sqlgg_source_parameter_Type.t) ~key ~statuses callback =
  module Type_ = Sqlgg_source_parameter_Type
  module Pick_Src = struct
  let query_active ~type_:__sqlgg_param_type ~p:__sqlgg_param_p : (_, _) t =
  let select db ~src:(__sqlgg_source_parameter_Src : ('i0, 'i1) Sqlgg_source_parameter_Src.t) ~key ~statuses callback =
  module Src = Sqlgg_source_parameter_Src
  module Pick_list = struct
  let query_active ~type_:__sqlgg_param_type ~p:__sqlgg_param_p : (_, _) t =
  let select db ~list:(__sqlgg_source_parameter_list : ('i0, 'i1) Sqlgg_source_parameter_list.t) ~key ~statuses callback =
  module List0 = Sqlgg_source_parameter_list
  module Pick_t = struct
  let query_active ~type_:__sqlgg_param_type ~p:__sqlgg_param_p : (_, _) t =
  let select db ~t:(__sqlgg_source_parameter_t : ('i0, 'i1) Sqlgg_source_parameter_t.t) ~key ~statuses callback =
  module T = Sqlgg_source_parameter_t
  module Pick_string = struct
  let query_active ~type_:__sqlgg_param_type ~p:__sqlgg_param_p : (_, _) t =
  let select db ~string:(__sqlgg_source_parameter_string : ('i0, 'i1) Sqlgg_source_parameter_string.t) ~key ~statuses callback =
  module String = Sqlgg_source_parameter_string

The respelled argument, module and builder work together:

  $ run_clients q run
  $ grep -F '[SQL]' run.out
  [SQL] SELECT s.id FROM (SELECT id, status FROM users WHERE status = 'on' AND id > 10) AS s WHERE s.id = 5 AND s.status IN ('a', 'b')

The code of the statement never sees the name of a source parameter: the relations are declared in a module
of a name of its own, which gets the name of the source parameter only after that code, and the chosen relation
is called by a value of its own. So the source parameter may be named after any word of that code, a module it
refers to included. Its own parameters are the exception, a source parameter cannot share the name of a parameter:

  $ words=$(tr -c 'A-Za-z0-9_' '\n' < q.ml | grep -E '^[A-Za-z]' | sort -u | grep -vxE 'key|statuses')
  $ test $(echo $words | wc -w) -gt 100
  $ write_queries $words
  $ generate q.sql > q.ml
  $ source_parameter_ocamlc -c q.ml

A list of values goes into the SQL as text, between the placeholders PostgreSQL numbers:

  $ write_queries src
  $ generate -params postgresql -dialect postgresql q.sql > q.ml
  $ cat > run_pg.ml <<'ML'
  > module Q = Q.Sqlgg (Print_impl)
  > open Q.Pick_src
  > let () =
  >   Print_impl.clear_mock_responses ();
  >   Print_impl.setup_select_response [];
  >   select () ~src:(Src.query_active ~type_:"on" ~p:10L) ~key:5L ~statuses:[ "a"; "b" ] (fun ~id:_ -> ())
  > ML
  $ run_clients q run_pg
  $ grep -F 'PREPARE' run_pg.out
  [MOCK] PREPARE[1]: SELECT s.id FROM (SELECT id, status FROM users WHERE status = $1 AND id > $2) AS s WHERE s.id = $3 AND s.status IN ('a', 'b')

A text substitution keeps its own argument when the source parameter would use the same label:

  $ cat ddl.sql > subst.sql
  $ cat >> subst.sql <<'SQL'
  > -- @pick | subst: src
  > SELECT COUNT(1) AS n FROM @src AS s WHERE '%%src%%' = 'x';
  > SQL
  $ generate subst.sql > subst.ml
  $ source_parameter_ocamlc -package extlib -c subst.ml
  $ source_parameter_ocamlc -package extlib -i subst.ml | sed -n '/val select :/,+4p' | sed -n '1,5p'
            val select :
              [> `RO ] T.connection ->
              src:string -> src0:Sqlgg_source_parameter_src.t -> T.Types.Int.t
            module Single :
              sig
