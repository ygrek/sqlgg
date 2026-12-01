-- @row_by_id
SELECT plain,
       id,
       note
  FROM acc
 WHERE id = @id;

-- @listed
SELECT a.plain,
       a.id AS acc_id,
       a.note
  FROM acc a;

-- @everything
SELECT
  *
  FROM acc;

-- @united
SELECT plain,
       note
  FROM acc
 UNION
SELECT plain,
       note
  FROM acc;
