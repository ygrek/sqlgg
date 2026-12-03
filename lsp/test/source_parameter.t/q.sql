CREATE TABLE users (id INT NOT NULL, name TEXT, email TEXT);
CREATE TABLE drafts (id INT, name TEXT NOT NULL);
CREATE TABLE logs (msg TEXT NOT NULL);

-- @names
SELECT s.id, s.name FROM @source AS s WHERE s.id > @min;

-- @nothing_fits
SELECT s.missing FROM @source AS s;

-- @hidden
SELECT s.id FROM @source AS s WHERE EXISTS (SELECT 1 FROM logs AS s WHERE s.msg IS NOT NULL);

-- @hidden_by_subquery
SELECT s.id FROM @source AS s WHERE EXISTS (SELECT 1 FROM (SELECT msg FROM logs) AS s WHERE s.msg <> '');

SELECT EXISTS (SELECT s.name FROM @people AS s) AS people,
       EXISTS (SELECT s.msg FROM @messages AS s) AS messages;
