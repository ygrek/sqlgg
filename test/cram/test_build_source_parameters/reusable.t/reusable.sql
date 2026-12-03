CREATE TABLE users (id INT NOT NULL, status TEXT NOT NULL);
CREATE TABLE archived (id INT NOT NULL, status TEXT NOT NULL);

-- @active_users | include: reuse
SELECT id, status FROM users WHERE status = @status;

-- @recent_users | include: reuse
SELECT id, status FROM users WHERE id > @min_id AND status <> @excluded;

-- @named_table | include: reuse
-- [sqlgg] subst=t
SELECT id, status FROM `%%t%%`;

-- @by_choice | include: reuse
SELECT id, status FROM users WHERE @c { All { TRUE } | Only { status = @st } };

-- @pick
SELECT @before AS before, s.id FROM @src AS s WHERE s.id > @after;

-- @pick_filtered
SELECT @before AS before, s.id FROM @src AS s JOIN users AS u ON u.id = @mid JOIN @src AS p ON p.id = s.id WHERE { s.id >= @min_id }? AND @filter { All { TRUE } | Status { s.status = @status } } AND s.id < @after;
