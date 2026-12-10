;SQL text, lib/sqlite/sql.inc: a table made by SQL, and each SELECT's rows
;as sqlite3 gave them for the same table, a line a row, | between values
(import "lib/sqlite/sql.inc")

(defq tmp (str "tests/tmp_sqlite_sql_" (pii-pid) ".db"))

(defun clear-tmp ()
	(each (# (if (pii-fstat (cat tmp %0)) (pii-remove (cat tmp %0)))) '("" "-clbak" "-clok" "-cltmp" "-journal")))

(defun value-text (v)
	;a value as sqlite3 prints it
	(cond ((nil? v) "") ((bytes? v) (obj-set (str-alloc (length v)) +str_data (length v) v))
		((double? v) (sqlite-affinity :text v)) ((str v))))

(defun rows-text (db sql)
	(apply (const cat) (map (# (cat (join (map (const value-text) %0) "|") "\n")) (sql-query db sql))))

(report-header "SQL: making a table")

(clear-tmp)
(defq db (sql-open tmp))
(assert-true "CREATE TABLE t" (sql-exec db "CREATE TABLE t (id INTEGER PRIMARY KEY, name TEXT, age INT, score REAL, tag, note TEXT)"))
(assert-true "INSERT INTO t VALUES" (sql-exec db "INSERT INTO t VALUES (1,'ann',31,2.5,'x','hello world'),(2,'Bob',42,NULL,7,'Hi'),(3,'cy',27,1.25,NULL,NULL),(4,'Dee',NULL,3.0,'7','abc'),(5,'eve',35,-1.5,2.5,'a_b%c'),(6,'Fay',31,0.0,'',''),(7,'gus',60,100.0,x'41',NULL)"))
(assert-true "CREATE INDEX t_age ON t" (sql-exec db "CREATE INDEX t_age ON t (age)"))

(report-header "SQL: SELECT, as sqlite3 gives it")

(assert-eq "SELECT * FROM t"
	"1|ann|31|2.5|x|hello world\n2|Bob|42||7|Hi\n3|cy|27|1.25||\n4|Dee||3.0|7|abc\n5|eve|35|-1.5|2.5|a_b%c\n6|Fay|31|0.0||\n7|gus|60|100.0|A|\n"
	(rows-text db "SELECT * FROM t"))
(assert-eq "SELECT name, age FROM t WHERE age > 30 ORDER BY name"
	"Bob|42\nFay|31\nann|31\neve|35\ngus|60\n"
	(rows-text db "SELECT name, age FROM t WHERE age > 30 ORDER BY name"))
(assert-eq "SELECT name FROM t WHERE age >= '35' ORDER BY id"
	"Bob\neve\ngus\n"
	(rows-text db "SELECT name FROM t WHERE age >= '35' ORDER BY id"))
(assert-eq "SELECT id FROM t WHERE tag = 7"
	"2\n"
	(rows-text db "SELECT id FROM t WHERE tag = 7"))
(assert-eq "SELECT id FROM t WHERE tag = '7'"
	"4\n"
	(rows-text db "SELECT id FROM t WHERE tag = '7'"))
(assert-eq "SELECT id FROM t WHERE tag IS NULL OR age IS NULL ORDER BY i"
	"3\n4\n"
	(rows-text db "SELECT id FROM t WHERE tag IS NULL OR age IS NULL ORDER BY id"))
(assert-eq "SELECT id, age * 2, age / 2, age % 7, -age FROM t ORDER BY i"
	"7|120|30|4|-60\n6|62|15|3|-31\n5|70|17|0|-35\n4||||\n3|54|13|6|-27\n2|84|21|0|-42\n1|62|15|3|-31\n"
	(rows-text db "SELECT id, age * 2, age / 2, age % 7, -age FROM t ORDER BY id DESC"))
(assert-eq "SELECT id, score * 2, score + age FROM t"
	"1|5.0|33.5\n2||\n3|2.5|28.25\n4|6.0|\n5|-3.0|33.5\n6|0.0|31.0\n7|200.0|160.0\n"
	(rows-text db "SELECT id, score * 2, score + age FROM t"))
(assert-eq "SELECT count(*), count(age), sum(age), min(age), max(age), t"
	"7|6|226|27|60|105.25\n"
	(rows-text db "SELECT count(*), count(age), sum(age), min(age), max(age), total(score) FROM t"))
(assert-eq "SELECT count(*) FROM t WHERE name LIKE '%E%'"
	"2\n"
	(rows-text db "SELECT count(*) FROM t WHERE name LIKE '%E%'"))
(assert-eq "SELECT id FROM t WHERE note LIKE 'a_b%' OR note LIKE '_i'"
	"2\n5\n"
	(rows-text db "SELECT id FROM t WHERE note LIKE 'a_b%' OR note LIKE '_i'"))
(assert-eq "SELECT id FROM t WHERE age BETWEEN 30 AND 40 ORDER BY age DE"
	"5\n1\n6\n"
	(rows-text db "SELECT id FROM t WHERE age BETWEEN 30 AND 40 ORDER BY age DESC, id"))
(assert-eq "SELECT id FROM t WHERE age NOT IN (31, 42) ORDER BY 1"
	"3\n5\n7\n"
	(rows-text db "SELECT id FROM t WHERE age NOT IN (31, 42) ORDER BY 1"))
(assert-eq "SELECT id FROM t WHERE age IN (31, NULL) ORDER BY id"
	"1\n6\n"
	(rows-text db "SELECT id FROM t WHERE age IN (31, NULL) ORDER BY id"))
(assert-eq "SELECT DISTINCT age FROM t ORDER BY age"
	"\n27\n31\n35\n42\n60\n"
	(rows-text db "SELECT DISTINCT age FROM t ORDER BY age"))
(assert-eq "SELECT upper(name), lower(name), length(note), typeof(tag), "
	"ANN|ann|11|text|real\nBOB|bob|2|integer|null\nCY|cy||null|real\nDEE|dee|3|text|real\nEVE|eve|5|real|real\nFAY|fay|0|text|real\nGUS|gus||blob|real\n"
	(rows-text db "SELECT upper(name), lower(name), length(note), typeof(tag), typeof(score) FROM t"))
(assert-eq "SELECT coalesce(tag, note, 'none'), ifnull(age, -1), nullif("
	"x|31|\n7|42|42\nnone|27|27\n7|-1|\n2.5|35|35\n|31|\nA|60|60\n"
	(rows-text db "SELECT coalesce(tag, note, 'none'), ifnull(age, -1), nullif(age, 31) FROM t"))
(assert-eq "SELECT substr(note, 2, 3), substr(note, -2) FROM t"
	"ell|ld\ni|Hi\n|\nbc|bc\n_b%|%c\n|\n|\n"
	(rows-text db "SELECT substr(note, 2, 3), substr(note, -2) FROM t"))
(assert-eq "SELECT name || '-' || age FROM t ORDER BY name"
	"Bob-42\n\nFay-31\nann-31\ncy-27\neve-35\ngus-60\n"
	(rows-text db "SELECT name || '-' || age FROM t ORDER BY name"))
(assert-eq "SELECT id FROM t ORDER BY score"
	"2\n5\n6\n3\n1\n4\n7\n"
	(rows-text db "SELECT id FROM t ORDER BY score"))
(assert-eq "SELECT id FROM t ORDER BY tag, id"
	"3\n5\n2\n6\n4\n1\n7\n"
	(rows-text db "SELECT id FROM t ORDER BY tag, id"))
(assert-eq "SELECT id, name FROM t ORDER BY id LIMIT 2 OFFSET 3"
	"4|Dee\n5|eve\n"
	(rows-text db "SELECT id, name FROM t ORDER BY id LIMIT 2 OFFSET 3"))
(assert-eq "SELECT id FROM t ORDER BY id LIMIT 1, 2"
	"2\n3\n"
	(rows-text db "SELECT id FROM t ORDER BY id LIMIT 1, 2"))
(assert-eq "SELECT 1 = 1.0, 'a' < 'b', 2 < '10', NULL = NULL, NULL IS NO"
	"1|1|1||0|1||0|1\n"
	(rows-text db "SELECT 1 = 1.0, 'a' < 'b', 2 < '10', NULL = NULL, NULL IS NOT NULL, NOT 0, 3 AND NULL, 0 AND NULL, 1 OR NULL"))
(assert-eq "SELECT 10 / 4, 10.0 / 4, 10 / 0, 7 % 0, 2 * 3 + 4 * 5, (2 + "
	"2|2.5|||26|20|2\n"
	(rows-text db "SELECT 10 / 4, 10.0 / 4, 10 / 0, 7 % 0, 2 * 3 + 4 * 5, (2 + 3) * 4, 1 - -1"))
(assert-eq "SELECT avg(age) FROM t WHERE age < 40"
	"31.0\n"
	(rows-text db "SELECT avg(age) FROM t WHERE age < 40"))
(assert-eq "SELECT max(name), min(note) FROM t"
	"gus|\n"
	(rows-text db "SELECT max(name), min(note) FROM t"))
(assert-eq "SELECT rowid, oid FROM t WHERE rowid < 3"
	"1|1\n2|2\n"
	(rows-text db "SELECT rowid, oid FROM t WHERE rowid < 3"))
(assert-eq "SELECT id FROM t WHERE age > 30 AND NOT (name = 'eve' OR sco"
	"1\n7\n"
	(rows-text db "SELECT id FROM t WHERE age > 30 AND NOT (name = 'eve' OR score < 1)"))
(assert-eq "SELECT id, typeof(score), score FROM t WHERE score = 3 ORDER"
	"4|real|3.0\n"
	(rows-text db "SELECT id, typeof(score), score FROM t WHERE score = 3 ORDER BY id"))
(assert-eq "SELECT name FROM t WHERE name > 'a' AND name < 'f' ORDER BY "
	"eve\ncy\nann\n"
	(rows-text db "SELECT name FROM t WHERE name > 'a' AND name < 'f' ORDER BY name DESC"))
(assert-eq "SELECT id FROM t WHERE age = 31 AND (score > 1 OR tag = '') "
	"1\n6\n"
	(rows-text db "SELECT id FROM t WHERE age = 31 AND (score > 1 OR tag = '') ORDER BY id"))
(assert-eq "SELECT count(*) FROM t WHERE note IS NOT NULL AND note != ''"
	"4\n"
	(rows-text db "SELECT count(*) FROM t WHERE note IS NOT NULL AND note != ''"))
(assert-eq "SELECT id, age FROM t ORDER BY age DESC, id DESC LIMIT 3"
	"7|60\n2|42\n5|35\n"
	(rows-text db "SELECT id, age FROM t ORDER BY age DESC, id DESC LIMIT 3"))
(assert-eq "SELECT abs(-5), abs(score), 'it''s' FROM t WHERE id = 5"
	"5|1.5|it's\n"
	(rows-text db "SELECT abs(-5), abs(score), 'it''s' FROM t WHERE id = 5"))
(assert-eq "SELECT id, age FROM t WHERE age ISNULL OR age NOTNULL AND ag"
	"3|27\n4|\n"
	(rows-text db "SELECT id, age FROM t WHERE age ISNULL OR age NOTNULL AND age < 30 ORDER BY id"))

(report-header "SQL: changing rows")

(assert-eq "INSERT the rowid" 9 (sql-exec db "INSERT INTO t (id, name) VALUES (9, 'ida')"))
(assert-eq "INSERT DEFAULT VALUES" 10 (sql-exec db "INSERT INTO t DEFAULT VALUES"))
(assert-eq "INSERT params" 11 (sql-exec db "INSERT INTO t (name, age, note) VALUES (?, ?, ?)" (list "jo" 19 "x")))
(assert-eq "UPDATE" 2 (sql-exec db "UPDATE t SET age = age + 1, note = upper(note) WHERE age < 30"))
(assert-eq "updated" "3|28|\n11|20|X\n" (rows-text db "SELECT id, age, note FROM t WHERE age < 30 ORDER BY id"))
(assert-eq "UPDATE of none" 0 (sql-exec db "UPDATE t SET age = 0 WHERE 0"))
(assert-eq "DELETE" 2 (sql-exec db "DELETE FROM t WHERE id >= 10"))
(assert-eq "statements in turn, the last's result" "ida\n"
	(progn (sql-exec db "DELETE FROM t WHERE id = 10; UPDATE t SET name = 'ida' WHERE id = 9")
		(rows-text db "SELECT name FROM t WHERE id = 9")))
(sql-exec db "BEGIN; DELETE FROM t; ROLLBACK")
(assert-eq "ROLLBACK" "8\n" (rows-text db "SELECT count(*) FROM t"))
(sql-exec db "BEGIN TRANSACTION; DELETE FROM t WHERE id = 9; INSERT INTO t (name) VALUES ('kay'); COMMIT")
(assert-eq "COMMIT" "kay\n" (rows-text db "SELECT name FROM t WHERE id = 8"))
(sql-exec db "CREATE UNIQUE INDEX t_name ON t (name)")
(assert-error "a statement that fails changes nothing" (sql-exec db "INSERT INTO t (name) VALUES ('lee'), ('ann')")
	"SQLite UNIQUE constraint failed")
(assert-eq "none of its rows" "0\n" (rows-text db "SELECT count(*) FROM t WHERE name = 'lee'"))
(assert-eq "DROP INDEX" :t (sql-exec db "DROP INDEX t_name"))
(assert-eq "DROP IF EXISTS of none" :t (sql-exec db "DROP TABLE IF EXISTS nope"))
(assert-eq "CREATE TABLE IF NOT EXISTS of one" :t (sql-exec db "CREATE TABLE IF NOT EXISTS t (x)"))
(sql-exec db "CREATE TABLE u (a INTEGER PRIMARY KEY, b TEXT)")
(assert-list-eq "the API reads it" '("t" "u") (sql-tables db))
(sql-exec db "DROP TABLE u")
(defq db (sql-open tmp))
(assert-eq "read back" "1|ann\n2|Bob\n" (rows-text db "SELECT id, name FROM t WHERE id < 3"))
(assert-eq "integrity" :t (sql-integrity db))

(report-header "SQL: what is refused")

(assert-error "GROUP BY" (sql-query db "SELECT age FROM t GROUP BY age") "SQL GROUP not supported")
(assert-error "a JOIN" (sql-query db "SELECT * FROM t JOIN t") "SQL JOIN not supported")
(assert-error "two tables" (sql-query db "SELECT * FROM t, t") "SQL a SELECT of two tables not supported")
(assert-error "an aggregate in an expression" (sql-query db "SELECT count(*) + 1 FROM t") "SQL COUNT not supported inside an expression")
(assert-error "INSERT OR" (sql-exec db "INSERT OR REPLACE INTO t VALUES (1)") "SQL INSERT OR not supported")
(assert-error "a statement not known" (sql-exec db "VACUUM") "SQL VACUUM not supported")
(assert-error "a function not known" (sql-query db "SELECT round(score) FROM t") "SQL function ROUND not supported")
(assert-error "a column not known" (sql-query db "SELECT nope FROM t") "SQL no such column: nope")
(assert-error "a bracket not closed" (sql-query db "SELECT (1 + 2 FROM t") "SQL ( not closed")
(assert-error "words left over" (sql-exec db "SELECT 1 2 3") "SQL not understood near")
(assert-error "not a SELECT" (sql-query db "DELETE FROM t") "(sql-query db text) not a SELECT")
(assert-error "a parameter not given" (sql-query db "SELECT ?") "SQL parameter not given")
(setq db :nil)
(clear-tmp)
