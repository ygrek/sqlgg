The type of a column or of a parameter that depends on the chosen relation comes from the module=
of the column: an id of one table is not an id of another one. A reusable query takes its own
parameters the same way.

  $ cat > q.sql <<'SQL'
  > CREATE TABLE users (
  >   -- [sqlgg] module=User_id
  >   id INT NOT NULL);
  > CREATE TABLE orders (
  >   -- [sqlgg] module=Order_id
  >   id INT NOT NULL,
  >   -- [sqlgg] module=User_id
  >   user_id INT NOT NULL);
  > -- @orders_of | include: reuse
  > SELECT id FROM orders WHERE user_id = @user_id;
  > -- @count_by_id
  > SELECT COUNT(1) AS n FROM @source AS s WHERE s.id = @id;
  > SQL
  $ for m in user_id order_id; do printf 'type t = Id of int64\nlet set_param (Id x) = x\nlet get_column x = Id x\n' > $m.ml; done
  $ . ../clients.sh
  $ generate q.sql > q.ml
  $ source_parameter_ocamlc -c user_id.ml order_id.ml q.ml
  $ source_parameter_ocamlc -i q.ml | sed -n "/module Count_by_id/,/ id:'i0/p"
        module Count_by_id :
          sig
            module Sqlgg_source_parameter_source :
              sig
                type 'i0 t = {
                  sql : string;
                  count : int;
                  set : T.params -> unit;
                  bind_id : T.params -> 'i0 -> unit;
                }
                val table_users : User_id.t t
                val table_orders : Order_id.t t
                val query_orders_of : user_id:User_id.t -> Order_id.t t
              end
            val select :
              [> `RO ] T.connection ->
              source:'i0 Sqlgg_source_parameter_source.t ->
              id:'i0 -> T.Types.Int.t

An id of orders is not an id of users:

  $ cat > wrong.ml <<'ML'
  > module Wrong (T : Sqlgg_traits.M) = struct
  >   module Q = Q.Sqlgg (T)
  >   let count db (order : Order_id.t) = Q.Count_by_id.select db ~source:Q.Count_by_id.Source.table_users ~id:order
  > end
  > ML
  $ source_parameter_ocamlc -c wrong.ml 2> error
  [2]
  $ tr -d '"' < error | tr -s ' \n' ' ' | grep -oF 'has type Order_id.t but an expression was expected of type User_id.t'
  has type Order_id.t but an expression was expected of type User_id.t

A value made of a column of the source parameter and of another column keeps a module when the two columns
agree on it, as it does with a table:

  $ printf -- '-- @owner\nSELECT COALESCE(s.id, o.user_id) AS x FROM orders o, @s AS s;\n' >> q.sql
  $ generate q.sql | sed -n '/module Owner/,/let select/p' | grep -oE 'let (table|query)_[a-z_]+|get_0 = .*'
  let table_users
  get_0 = (fun row idx -> User_id.get_column (T.get_column_int64 row idx));
  let table_orders
  get_0 = (fun row idx -> T.get_column_Int row idx);
  let query_orders_of
  get_0 = (fun row idx -> T.get_column_Int row idx);

A codec given without module= is just called, the type it gives is inferred:

  $ printf 'CREATE TABLE a (\n-- [sqlgg] get_column=Codec.read\nid INT NOT NULL);\nCREATE TABLE b (id TEXT NOT NULL);\nSELECT s.id FROM @s AS s;\n' > q.sql
  $ sqlgg -no-header -gen caml q.sql | grep -o 'get_0 = .*' | sort -u
  get_0 = (fun row idx -> Codec.read (T.get_column_int64 row idx));
  get_0 = (fun row idx -> T.get_column_Text row idx);

A reusable query uses a bare set_param codec for each occurrence of its own argument:

  $ cat > q.sql <<'SQL'
  > CREATE TABLE accounts (
  >   id INT NOT NULL,
  >   -- [sqlgg] set_param=Codec.write
  >   owner_id INT NOT NULL);
  > -- @accounts_of | include: reuse
  > SELECT id FROM accounts WHERE owner_id = @owner OR owner_id = @owner;
  > -- @pick
  > SELECT s.id FROM @source AS s WHERE s.id > @after;
  > SQL
  $ cat > codec.ml <<'ML'
  > type t = Owner of int64
  > let write (Owner id) = id
  > ML
  $ cat > run_codec.ml <<'ML'
  > let () =
  >   let module Queries = Q.Sqlgg (Print_impl) in
  >   Print_impl.clear_mock_responses ();
  >   Print_impl.setup_select_response [];
  >   let source = Queries.Pick.Source.query_accounts_of ~owner:(Codec.Owner 42L) in
  >   Queries.Pick.select () ~source ~after:5L (fun ~id:_ -> ())
  > ML
  $ generate q.sql > q.ml
  $ source_parameter_ocamlc -c -o print_impl.cmo ../../print_impl.ml
  $ source_parameter_ocamlc -package unix -linkpkg -o run_codec.exe print_impl.cmo codec.ml q.ml run_codec.ml
  $ ./run_codec.exe | grep -F '[SQL]'
  [SQL] SELECT s.id FROM (SELECT id FROM accounts WHERE owner_id = 42 OR owner_id = 42) AS s WHERE s.id > 5

A getter difference does not change inputs, and a setter difference does not change outputs:

  $ cat > q.sql <<'SQL'
  > CREATE TABLE a (
  >   -- [sqlgg] get_column=Codec.read
  >   input_id INT NOT NULL,
  >   -- [sqlgg] set_param=Codec.write
  >   output_id INT NOT NULL);
  > CREATE TABLE b (input_id INT NOT NULL, output_id INT NOT NULL);
  > -- @pick
  > SELECT s.output_id FROM @source AS s WHERE s.input_id = @key OR s.input_id IN @ids;
  > SQL
  $ generate q.sql > q.ml
  $ source_parameter_ocamlc -c q.ml
  $ grep -E 'get_0|bind_key' q.ml
  [1]

A list still cannot vary in the setter it needs:

  $ printf 'SELECT COUNT(1) FROM @source AS s WHERE s.output_id IN @ids;\n' >> q.sql
  $ generate q.sql > /dev/null
  Fatal error: exception Failure("the type of the values of this list depends on a source parameter, not supported yet (at @ids)")
  [2]

Enum modules are available both for a reusable relation's own arguments and for
types that depend on the relation. The sets ["a_b", "c"] and ["a", "b_c"] need
different readers and writers:

  $ cat > q.sql <<'SQL'
  > CREATE TABLE accounts (id INT NOT NULL, state ENUM('a_b', 'c') NOT NULL,
  >   status ENUM('on', 'off') NOT NULL);
  > CREATE TABLE orders (id INT NOT NULL, state ENUM('a', 'b_c') NOT NULL);
  > -- @active | include: reuse
  > SELECT id, state FROM accounts WHERE status = @status;
  > -- @pick
  > SELECT s.state FROM @source AS s WHERE s.state = @state;
  > SQL
  $ cat > run_enum.ml <<'ML'
  > let () =
  >   let module Queries = Q.Sqlgg (struct
  >     include Print_impl
  >     module Make_enum (E : Sqlgg_traits.Enum) = struct
  >       include Print_impl.Make_enum (E)
  >       let get_column row i = E.inj (Print_impl.get_column_Text row i)
  >     end
  >   end) in
  >   Print_impl.clear_mock_responses ();
  >   Print_impl.setup_select_response [Print_impl.make_mock_row [`Text "c"]];
  >   let source = Queries.Pick.Source.query_active ~status:`On in
  >   Queries.Pick.select () ~source ~state:`A_b (fun ~state -> assert (state = `C));
  >   Print_impl.setup_select_response [Print_impl.make_mock_row [`Text "b_c"]];
  >   Queries.Pick.select () ~source:Queries.Pick.Source.table_orders ~state:`A (fun ~state -> assert (state = `B_c))
  > ML
  $ generate q.sql > q.ml
  $ source_parameter_ocamlc -package unix -linkpkg -o run_enum.exe print_impl.cmo q.ml run_enum.ml
  $ ./run_enum.exe > enum.out
  $ grep -F '[SQL]' enum.out
  [SQL] SELECT s.state FROM (SELECT id, state FROM accounts WHERE status = 'on') AS s WHERE s.state = 'a_b'
  [SQL] SELECT s.state FROM `orders` AS s WHERE s.state = 'a'
