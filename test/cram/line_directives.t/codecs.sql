CREATE TABLE acc (
  -- [sqlgg] module=Acc_id
  id INT NOT NULL PRIMARY KEY,
  -- [sqlgg] module=Note
  note TEXT NULL,
  plain INT NOT NULL
);

-- @by_ids
SELECT id, plain
  FROM acc
 WHERE (id, plain) IN @pairs
   AND id IN @ids;

-- @set_note
UPDATE acc
   SET plain = @plain,
       /* a comment
          over two lines */
       note = @note
 WHERE id = @id;

-- [sqlgg] include=reuse
-- @one_acc
SELECT id FROM acc WHERE id = @some_id;

-- @from_shared
WITH x AS &one_acc
SELECT x.id
  FROM x;

-- [sqlgg] dynamic_select=true
-- @pick
SELECT plain,
       note
  FROM acc
 WHERE id = @id;

-- [sqlgg] include=reuse
-- @some_accs
SELECT id FROM acc WHERE id IN @acc_ids;

-- @from_shared_in
WITH y AS &some_accs
SELECT y.id
  FROM y;
