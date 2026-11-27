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
  $ grep -E '^  module Pick|^    module [A-Za-z0-9_]+ : |val query_active|^          let select' q.ml | sed -e 's/^ *//' -e 's/ -> (.*//' -e 's/ = Sqlgg_statement.*//'
  module Pick_src = struct
  val query_active : type_:T.Types.Text.t -> p:T.Types.Int.t
  let select db ~src:(__sqlgg_slot_src : ('i0, 'i1) Sqlgg_slot_src.t) ~key ~statuses callback =
  module Src : Sqlgg_statement.Sqlgg_slot_src
  module Pick_type = struct
  val query_active : type_:T.Types.Text.t -> p:T.Types.Int.t
  let select db ~type_:(__sqlgg_slot_type : ('i0, 'i1) Sqlgg_slot_type_.t) ~key ~statuses callback =
  module Type_ : Sqlgg_statement.Sqlgg_slot_type_
  module Pick_Type = struct
  val query_active : type_:T.Types.Text.t -> p:T.Types.Int.t
  let select db ~type_:(__sqlgg_slot_Type : ('i0, 'i1) Sqlgg_slot_type_.t) ~key ~statuses callback =
  module Type_ : Sqlgg_statement.Sqlgg_slot_type_
  module Pick_Src = struct
  val query_active : type_:T.Types.Text.t -> p:T.Types.Int.t
  let select db ~src:(__sqlgg_slot_Src : ('i0, 'i1) Sqlgg_slot_src.t) ~key ~statuses callback =
  module Src : Sqlgg_statement.Sqlgg_slot_src
  module Pick_list = struct
  val query_active : type_:T.Types.Text.t -> p:T.Types.Int.t
  let select db ~list:(__sqlgg_slot_list : ('i0, 'i1) Sqlgg_slot_list.t) ~key ~statuses callback =
  module List0 : Sqlgg_statement.Sqlgg_slot_list
  module Pick_t = struct
  val query_active : type_:T.Types.Text.t -> p:T.Types.Int.t
  let select db ~t:(__sqlgg_slot_t : ('i0, 'i1) Sqlgg_slot_t.t) ~key ~statuses callback =
  module T : Sqlgg_statement.Sqlgg_slot_t
  module Pick_string = struct
  val query_active : type_:T.Types.Text.t -> p:T.Types.Int.t
  let select db ~string:(__sqlgg_slot_string : ('i0, 'i1) Sqlgg_slot_string.t) ~key ~statuses callback =
  module String : Sqlgg_statement.Sqlgg_slot_string

The respelled argument, module and builder work together:

  $ cp ../../print_impl.ml .
  $ ocamlfind ocamlc -package unix,sqlgg.traits -I . -linkpkg -o run.exe print_impl.ml q.ml run.ml
  $ ./run.exe | grep -F '[SQL]'
  [SQL] SELECT s.id FROM (SELECT id, status FROM users WHERE status = 'on' AND id > 10) AS s WHERE s.id = 5 AND s.status IN ('a', 'b')

The code of the statement never sees the name of a slot: it is a functor of the modules of the
slots, applied to them once they are declared, and calls the chosen relation by a value of its
own. So the slot may be named after any word of that code, a module it refers to included. Its own
parameters are the exception, a slot cannot share the name of a parameter:

  $ words=$(tr -c 'A-Za-z0-9_' '\n' < q.ml | grep -E '^[A-Za-z]' | sort -u | grep -vxE 'key|statuses')
  $ test $(echo $words | wc -w) -gt 100
  $ gen $words
  $ ocamlfind ocamlc -package sqlgg.traits -c q.ml
