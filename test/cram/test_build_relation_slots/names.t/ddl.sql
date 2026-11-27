CREATE TABLE users (id INT NOT NULL, status TEXT NOT NULL);
CREATE TABLE tags (id TEXT NOT NULL, status TEXT NOT NULL);

-- @active | include: reuse
SELECT id, status FROM users WHERE status = @type AND id > @p;
