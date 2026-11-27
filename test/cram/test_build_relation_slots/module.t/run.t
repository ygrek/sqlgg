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
  $ sqlgg -no-header -gen caml -params unnamed -dialect mysql q.sql > q.ml
  $ ocamlfind ocamlc -package sqlgg.traits -c user_id.ml order_id.ml q.ml
  $ ocamlfind ocamlc -package sqlgg.traits -i q.ml | sed -n "/module Count_by_id/,/ id:'i0/p"
        module Count_by_id :
          sig
            module Source :
              sig
                type _ t = private
                    Table_users : User_id.t t
                  | Table_orders : Order_id.t t
                  | Query_orders_of : User_id.t -> Order_id.t t
                val table_users : User_id.t t
                val table_orders : Order_id.t t
                val query_orders_of : user_id:User_id.t -> Order_id.t t
              end
            val select :
              [> `RO ] T.connection ->
              source:'i0 Source.t -> id:'i0 -> T.Types.Int.t

An id of orders is not an id of users:

  $ cat > wrong.ml <<'ML'
  > module Wrong (T : Sqlgg_traits.M) = struct
  >   module Q = Q.Sqlgg (T)
  >   let count db (order : Order_id.t) = Q.Count_by_id.select db ~source:Q.Count_by_id.Source.table_users ~id:order
  > end
  > ML
  $ OCAML_COLOR=never ocamlfind ocamlc -package sqlgg.traits -c wrong.ml 2>&1 | tr -s ' \n' ' ' | grep -o 'has type Order_id.t but an expression was expected of type User_id.t'
  has type Order_id.t but an expression was expected of type User_id.t

A codec given without module= has no type to name:

  $ printf 'CREATE TABLE a (\n-- [sqlgg] get_column=Codec.read\nid INT NOT NULL);\nCREATE TABLE b (id TEXT NOT NULL);\nSELECT s.id FROM @s AS s;\n' > q.sql
  $ sqlgg -no-header -gen caml q.sql 2>&1 >/dev/null | grep exception | sed 's/^Fatal error: exception //'
  Failure("column id depends on a relation slot and has a codec without module=, its type is not known")
