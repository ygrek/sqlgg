A dropped join takes its leading whitespace, a kept one is spliced with a single space.

  $ cat whitespace.sql | sqlgg -no-header -gen caml_io -params unnamed -gen caml -dialect mysql - > whitespace.ml
  $ diff whitespace.ml whitespace.compare.ml

  $ cp ../../print_impl.ml .
  $ ocamlfind ocamlc -package sqlgg.traits -I . -c print_impl.ml
  $ ocamlfind ocamlc -package sqlgg.traits,sqlgg -I . -c whitespace.ml
  $ ocamlfind ocamlc -package unix,sqlgg.traits -I . -linkpkg -o run.exe whitespace.cmo print_impl.cmo run.ml
  $ ./run.exe
  === ws: pick id -> both joins dropped, no gaps ===
  [MOCK SELECT_ONE_MAYBE] Connection type: [> `RO ]
  [MOCK] PREPARE[1]: SELECT u.id
  FROM users u
  WHERE u.note = '  two  spaces  inside  ' AND u.id = ?
  [SQL] SELECT u.id
  FROM users u
  WHERE u.note = '  two  spaces  inside  ' AND u.id = 1
  [MOCK] Returning no rows
  === ws: pick id + bio -> profiles kept, billing gap collapsed ===
  [MOCK SELECT_ONE_MAYBE] Connection type: [> `RO ]
  [MOCK] PREPARE[2]: SELECT u.id, p.bio
  FROM users u LEFT JOIN profiles p ON p.user_id = u.id
  WHERE u.note = '  two  spaces  inside  ' AND u.id = ?
  [SQL] SELECT u.id, p.bio
  FROM users u LEFT JOIN profiles p ON p.user_id = u.id
  WHERE u.note = '  two  spaces  inside  ' AND u.id = 1
  [MOCK] Returning no rows
  === ws: pick id + plan -> profiles gap collapsed, billing kept ===
  [MOCK SELECT_ONE_MAYBE] Connection type: [> `RO ]
  [MOCK] PREPARE[3]: SELECT u.id, b.plan
  FROM users u LEFT JOIN billing b ON b.user_id = u.id
  WHERE u.note = '  two  spaces  inside  ' AND u.id = ?
  [SQL] SELECT u.id, b.plan
  FROM users u LEFT JOIN billing b ON b.user_id = u.id
  WHERE u.note = '  two  spaces  inside  ' AND u.id = 1
  [MOCK] Returning no rows
  === ws: pick all -> both joins, single spaces ===
  [MOCK SELECT_ONE_MAYBE] Connection type: [> `RO ]
  [MOCK] PREPARE[4]: SELECT u.id, p.bio, b.plan
  FROM users u LEFT JOIN profiles p ON p.user_id = u.id LEFT JOIN billing b ON b.user_id = u.id
  WHERE u.note = '  two  spaces  inside  ' AND u.id = ?
  [SQL] SELECT u.id, p.bio, b.plan
  FROM users u LEFT JOIN profiles p ON p.user_id = u.id LEFT JOIN billing b ON b.user_id = u.id
  WHERE u.note = '  two  spaces  inside  ' AND u.id = 1
  [MOCK] Returning no rows
