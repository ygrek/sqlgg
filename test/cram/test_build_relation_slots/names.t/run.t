A relation slot is an argument of the generated functions and a module next to them, both named
after the slot. A name OCaml does not accept is respelled: a keyword gets an underscore, the
argument starts with a lowercase letter, and a module named as another module of the statement
(Single, Fold, List) gets a number. The parameters of a reusable query label the arguments of its
builder the same way.

One statement for every slot name given:

  $ gen() {
  >   { cat ddl.sql
  >     for slot in "$@"; do
  >       printf -- '-- @pick_%s\nSELECT s.id FROM @%s AS s WHERE s.id = @key AND s.status IN @statuses;\n' "$slot" "$slot"
  >     done
  >   } > q.sql
  >   sqlgg -no-header -gen caml -params unnamed -dialect mysql q.sql > q.ml
  > }

  $ gen src type Type Src list t string
  $ grep -E '^  module Pick|^      let query_active|^    let select|^    module [A-Za-z0-9_]+ = Sqlgg_slot' q.ml | sed -e 's/^ *//'
  module Pick_src = struct
  let query_active ~type_:__sqlgg_param_type ~p:__sqlgg_param_p : (_, _) t =
  let select db ~src:(__sqlgg_slot_src : ('i0, 'i1) Sqlgg_slot_src.t) ~key ~statuses callback =
  module Src = Sqlgg_slot_src
  module Pick_type = struct
  let query_active ~type_:__sqlgg_param_type ~p:__sqlgg_param_p : (_, _) t =
  let select db ~type_:(__sqlgg_slot_type : ('i0, 'i1) Sqlgg_slot_type.t) ~key ~statuses callback =
  module Type_ = Sqlgg_slot_type
  module Pick_Type = struct
  let query_active ~type_:__sqlgg_param_type ~p:__sqlgg_param_p : (_, _) t =
  let select db ~type_:(__sqlgg_slot_Type : ('i0, 'i1) Sqlgg_slot_Type.t) ~key ~statuses callback =
  module Type_ = Sqlgg_slot_Type
  module Pick_Src = struct
  let query_active ~type_:__sqlgg_param_type ~p:__sqlgg_param_p : (_, _) t =
  let select db ~src:(__sqlgg_slot_Src : ('i0, 'i1) Sqlgg_slot_Src.t) ~key ~statuses callback =
  module Src = Sqlgg_slot_Src
  module Pick_list = struct
  let query_active ~type_:__sqlgg_param_type ~p:__sqlgg_param_p : (_, _) t =
  let select db ~list:(__sqlgg_slot_list : ('i0, 'i1) Sqlgg_slot_list.t) ~key ~statuses callback =
  module List0 = Sqlgg_slot_list
  module Pick_t = struct
  let query_active ~type_:__sqlgg_param_type ~p:__sqlgg_param_p : (_, _) t =
  let select db ~t:(__sqlgg_slot_t : ('i0, 'i1) Sqlgg_slot_t.t) ~key ~statuses callback =
  module T = Sqlgg_slot_t
  module Pick_string = struct
  let query_active ~type_:__sqlgg_param_type ~p:__sqlgg_param_p : (_, _) t =
  let select db ~string:(__sqlgg_slot_string : ('i0, 'i1) Sqlgg_slot_string.t) ~key ~statuses callback =
  module String = Sqlgg_slot_string

The respelled argument, module and builder work together:

  $ cp ../../print_impl.ml .
  $ ocamlfind ocamlc -package unix,sqlgg.traits -I . -linkpkg -o run.exe print_impl.ml q.ml run.ml
  $ ./run.exe | grep -F '[SQL]'
  [SQL] SELECT s.id FROM (SELECT id, status FROM users WHERE status = 'on' AND id > 10) AS s WHERE s.id = 5 AND s.status IN ('a', 'b')

The code of the statement never sees the name of a slot: the relations are declared in a module
of a name of its own, which gets the name of the slot only after that code, and the chosen relation
is called by a value of its own. So the slot may be named after any word of that code, a module it
refers to included. Its own parameters are the exception, a slot cannot share the name of a parameter:

  $ words=$(tr -c 'A-Za-z0-9_' '\n' < q.ml | grep -E '^[A-Za-z]' | sort -u | grep -vxE 'key|statuses')
  $ test $(echo $words | wc -w) -gt 100
  $ gen $words
  $ ocamlfind ocamlc -package sqlgg.traits -c q.ml
