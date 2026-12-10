;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; SQLite databases
;
; A task opens a database file, reads its tables and changes them, and the
; file stays one that SQLite itself reads, and that this reads when SQLite
; wrote it. Rows are lists of values in column order: :nil for NULL, a num
; for an INTEGER, a double for a REAL, a str for TEXT and bytes for a BLOB.
; A fixed given is taken as a double. Each column's affinity is applied as
; a row is stored, as SQLite applies it.
;
; A table is read whole the first time it is used. A change is made to the
; rows held, and a commit writes the whole file again, dense, every b-tree
; rebuilt, so there are no page splits and no freelist: the trees of what
; did not change copied entry for entry, the changed ones and their indexes
; made from their rows. Outside (sql-tx) each change commits; inside, the
; changes commit together when the outermost ends, or none do if it throws.
;
; A commit holds the @Lock write lock of the file's path, and refuses if the
; file changed since it was read. It writes the file whole as <path>-cltmp
; and (pii-rename)s it over the file, in one step, so a reader finds the old
; or the new; an open that finds a -cltmp removes it, the file untouched.
; On a host older than 4, with no rename, it keeps the old file as
; <path>-clbak, then writes <path>-clok to say the copy is whole, writes the
; file, and removes both: an open that finds the mark puts the copy back,
; one that finds only the copy removes it. A file with a live -journal or
; -wal of SQLite's is refused, to be opened by SQLite first.
;
; What this can not write it refuses, naming why: a WITHOUT ROWID table, a
; CHECK or generated column, AUTOINCREMENT, a collation but BINARY, an index
; of an expression or of part of a table, a trigger, an auto-vacuum file. It
; reads them.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./format.inc")
(import "./parse.inc")
(import "service/lock/app.inc")

;module
(env-push)

(defq +sqlite_new_page 4096 +sqlite_buckets 101 +sqlite_max_rowid 0x7fffffffffffffff
	+sqlite_rowid_names ''("ROWID" "OID" "_ROWID_")
	+sqlite_least (n2d -9223372036854775808) +sqlite_most (n2d 9223372036854775807))

;;;;;;;;;;;;;;;;;;;;;;;;;;;
; affinity and conversion
;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun sqlite-text-number (s)
	; (sqlite-text-number str) -> :nil | num | double
	;the number text is, spaces about it let be, as SQLite reads one: digits,
	;a point and an exponent, a sign before
	(defq s (trim s) n (length s) i 0 digits 0 real :nil)
	(and (< i n) (find (elem-get s i) "+-") (setq i (inc i)))
	(while (and (< i n) (find (elem-get s i) "0123456789")) (setq i (inc i) digits (inc digits)))
	(when (and (< i n) (eql (elem-get s i) "."))
		(setq real :t i (inc i))
		(while (and (< i n) (find (elem-get s i) "0123456789")) (setq i (inc i) digits (inc digits))))
	(when (and (> digits 0) (< i n) (find (elem-get s i) "eE"))
		(setq real :t i (inc i))
		(and (< i n) (find (elem-get s i) "+-") (setq i (inc i)))
		(defq e i)
		(while (and (< i n) (find (elem-get s i) "0123456789")) (setq i (inc i)))
		(if (= e i) (setq digits 0)))
	(if (eql (first s) "+") (setq s (slice s 1 -1)))
	(cond
		((or (= digits 0) (/= i n)) :nil)
		((and (not real) (<= digits 18)) (str-to-num s))
		(:t (str-to-double s))))

(defun sqlite-whole (d)
	; (sqlite-whole double) -> :nil | num
	;the integer a double is, if it is one SQLite keeps as an integer
	(and (<= +sqlite_least d) (< d +sqlite_most)
		(= (n2d (defq i (n2i d))) d)
		i))

(defun sqlite-double-text (d)
	; (sqlite-double-text double) -> str
	;a REAL as text, a whole one with its .0
	(double-to-str d 14))

(defun sqlite-affinity (aff v)
	; (sqlite-affinity affinity value) -> value
	;the value as a column of the affinity stores it
	(cond
		((nil? v) v)
		((bytes? v) v)
		((eql aff :blob) (if (and (fixed? v) (not (double? v))) (n2d v) v))
		((eql aff :text)
			(cond
				((double? v) (sqlite-double-text v))
				((fixed? v) (sqlite-double-text (n2d v)))
				((num? v) (str v))
				(:t v)))
		(:t ;integer, real and numeric
			(and (str? v) (defq n (sqlite-text-number v)) (setq v n))
			(and (fixed? v) (not (double? v)) (setq v (n2d v)))
			(cond
				((str? v) v)
				((eql aff :real) (if (double? v) v (n2d v)))
				((double? v) (ifn (sqlite-whole v) v))
				(:t v)))))

(defun sqlite-key-str (values)
	; (sqlite-key-str values) -> :nil | str
	;the values as the key of a unique set, numbers that are equal the same,
	;:nil if one is NULL, as NULLs are never equal
	(unless (some (const nil?) values)
		(sqlite-record-str (map (# (if (and (double? %0) (defq i (sqlite-whole %0))) i %0)) values))))

;;;;;;;;;;;;
; the file
;;;;;;;;;;;;

(defun sqlite-size (path)
	; (sqlite-size path) -> :nil | bytes
	(if (defq info (pii-fstat path)) (second info)))

(defun sqlite-locked (path mode)
	; (sqlite-locked path mode)
	(unless (lock-claim-rpc path mode)
		(throw "SQLite file can not be locked, no @Lock service !" path)))

(defun sqlite-recover (path)
	; (sqlite-recover path)
	;a commit cut short put right: a file not yet renamed over it gone, a
	;whole copy back, a part of one gone
	(when (or (sqlite-size (cat path "-cltmp")) (sqlite-size (cat path "-clok"))
			(sqlite-size (cat path "-clbak")))
		(sqlite-locked path +lock_mode_write)
		(if (sqlite-size (cat path "-cltmp")) (pii-remove (cat path "-cltmp")))
		(when (sqlite-size (cat path "-clok"))
			(save (load (cat path "-clbak")) path)
			(pii-remove (cat path "-clok")))
		(if (sqlite-size (cat path "-clbak")) (pii-remove (cat path "-clbak")))
		(lock-release-rpc path)))

(defun sqlite-head-of (path)
	; (sqlite-head-of path) -> :nil | str
	;the first 100 bytes of the file as it is now
	(when (defq stream (file-stream path))
		(defq head (read-blk stream +sqlite_header_size) stream :nil)
		head))

;;;;;;;;;;;;;
; the schema
;;;;;;;;;;;;;

;a schema row is (rowid (type name tbl_name rootpage sql)), rootpage -1 for a
;tree not yet written

(defun sqlite-name= (a b)
	; (sqlite-name= str str) -> :t | :nil
	(eql (to-upper a) (to-upper b)))

(defun sqlite-schema-row (db name)
	; (sqlite-schema-row db name) -> :nil | row
	(some (# (if (sqlite-name= (second (second %0)) name) %0)) (get :schema db)))

(defun sqlite-col-index (info name)
	; (sqlite-col-index table_info name) -> :nil | -1 | idx
	;a column's place, -1 the rowid if no column has its name
	(cond
		((some (# (if (sqlite-name= (get :name %0) name) (!))) (get :cols info)))
		((some (# (eql (to-upper name) %0)) +sqlite_rowid_names) -1)))

(defun sqlite-col-of (info name)
	; (sqlite-col-of table_info name) -> idx
	(ifn (sqlite-col-index info name)
		(throw (cat "SQLite no such column: " name " !") (get :name info))))

(defun sqlite-table-entry (db name)
	; (sqlite-table-entry db name) -> entry
	(defq tables (get :tables db))
	(cond
		((some (# (if (sqlite-name= (get :name %0) name) %0)) tables))
		((defq row (some (# (and (eql (first (second %0)) "table")
					(sqlite-name= (second (second %0)) name) %0)) (get :schema db)))
			(bind '(& (& tname & root sql)) row)
			(bind '(kind info) (sql-schema-sql sql))
			(defq ncols (length (get :cols info)) defaults (map (# (get :default %0)) (get :cols info)))
			(def (defq entry (env 1)) :name tname :info info :dirty :nil :uniques :nil
				:rows (cond
					((<= root 0) (list))
					((get :without_rowid info)
						;its records have the key's columns first, then the rest, and
						;its rows are numbered as read, having no rowids
						(defq order (map (# (sqlite-col-index info (first %0)))
								(second (some (# (if (eql (first %0) :pk) %0)) (get :keys info))))
							order (cat order (filter (# (not (find %0 order))) (map! (const !) '() 0 ncols))))
						(map (lambda (payload)
								(defq vals (sqlite-record payload) out (cat defaults))
								(each (lambda (at v) (elem-set out at v)) order vals)
								(list (inc (!)) out))
							(sqlite-tree (get :data db) (get :ps db) (get :u db) root)))
					(:t (map (lambda ((rowid payload))
							(defq vals (sqlite-record payload))
							;a row from before a column was added has its default
							(if (< (length vals) ncols)
								(setq vals (cat vals (slice defaults (length vals) ncols))))
							(list rowid vals))
						(sqlite-tree (get :data db) (get :ps db) (get :u db) root)))))
			(push tables entry)
			entry)
		((throw (cat "SQLite no such table: " name " !") name))))

(defun sqlite-parsed (db sql)
	; (sqlite-parsed db sql) -> (kind info)
	;a CREATE of the schema parsed once, kept by its text, which it is of
	;alone, so never wrong to keep
	(defq parsed (get :parsed db))
	(unless (defq kept (. parsed :find sql))
		(. parsed :insert sql (setq kept (sql-schema-sql sql))))
	kept)

(defun sqlite-index-infos (db tbl_name)
	; (sqlite-index-infos db table) -> ((name cols desc unique writable) ...)
	;the indexes of a table, each's columns as places, :nil if it is not one
	;this library can keep
	(defq info (get :info (sqlite-table-entry db tbl_name)) autos (get :keys info))
	(reduce (lambda (out (rowid (kind name tname root sql)))
			(when (and (eql kind "index") (sqlite-name= tname tbl_name))
				(defq cols :nil unique :t ok :t)
				(cond
					((nil? sql)
						;an autoindex, sqlite_autoindex_<table>_<n>, the nth key
						(defq n (str-to-num (slice name (rfind "_" name) -1)))
						(ifn (<= 1 n (length autos)) (setq ok :nil)
							(setq cols (second (elem-get autos (dec n))))))
					(:t (bind '(& idx) (sqlite-parsed db sql))
						(setq cols (get :cols idx) unique (get :unique idx))
						(if (get :where idx) (setq ok :nil))))
				(setq ok (and ok (every (lambda ((cname desc coll))
						(and cname (or (nil? coll) (eql coll "BINARY"))
							(defq at (sqlite-col-index info cname))
							(or (= at -1)
								(nil? (defq ci_coll (get :collate (elem-get (get :cols info) at))))
								(eql ci_coll "BINARY"))))
					cols)))
				(push out (if ok
					(list name (map (# (if (eql (defq at (sqlite-col-index info (first %0)))
							(get :ipk info)) -1 at)) cols)
						(map (const second) cols) unique :t)
					(list name :nil :nil unique :nil))))
			out)
		(get :schema db) (list)))

;;;;;;;;;;;;
; the tables
;;;;;;;;;;;;

;a table entry: :name, :info its parsed CREATE, :rows ((rowid values) ...)
;in rowid order, the INTEGER PRIMARY KEY's place :nil in values, :dirty, and
;:uniques ((positions fmap) ...) of each unique index, made when first wanted

(defun sqlite-why (info)
	; (sqlite-why table_info) -> :nil | str
	;why this library can not write a table, from its CREATE alone
	(cond
		((get :without_rowid info) "a WITHOUT ROWID table")
		((get :check info) "a CHECK constraint")
		((get :generated info) "a generated column")
		((get :autoincrement info) "AUTOINCREMENT")
		((some (# (nor (nil? (get :collate %0)) (eql (get :collate %0) "BINARY"))) (get :cols info))
			"a collation but BINARY")))

(defun sqlite-writable (db entry)
	; (sqlite-writable db entry) -> entry
	;the entry if this library can write it, else why not, thrown
	(defq info (get :info entry) why (cond
			((get :readonly db))
			((sqlite-why info))
			((some (# (and (eql (first (second %0)) "trigger")
					(sqlite-name= (third (second %0)) (get :name entry)))) (get :schema db))
				"a trigger")
			((some (# (not (elem-get %0 4))) (sqlite-index-infos db (get :name entry)))
				"an index this library can not keep")))
	(if why (throw (cat "SQLite can not write " (get :name entry) ", " why " !") (get :path db)))
	entry)

(defun sqlite-key-values (cols rowid vals)
	; (sqlite-key-values positions rowid values) -> values
	(map (# (if (= %0 -1) rowid (elem-get vals %0))) cols))

(defun sqlite-uniques (db entry)
	; (sqlite-uniques db entry) -> ((positions fmap) ...)
	;the key sets of the table's unique indexes, made the first time asked,
	;kept in the entry till a change of its indexes lets them go
	(unless (get :uniques entry)
		(defq rows (get :rows entry) buckets (max +sqlite_buckets (>> (length rows) 2)))
		(def entry :uniques (map (lambda ((& cols & &ignore))
				(defq set (Fmap buckets))
				(each (lambda ((rowid vals))
						(if (defq k (sqlite-key-str (sqlite-key-values cols rowid vals)))
							(. set :insert k rowid)))
					rows)
				(list cols set))
			(filter (# (elem-get %0 3)) (sqlite-index-infos db (get :name entry))))))
	(get :uniques entry))

(defun sqlite-user-row (info rowid vals)
	; (sqlite-user-row table_info rowid values) -> row
	;a row as a caller has it: the rowid in its INTEGER PRIMARY KEY, a REAL
	;column's whole number a double, as SQLite stored it to save room
	(defq ipk (get :ipk info))
	(map (lambda (v col)
			(cond
				((and ipk (= (!) ipk)) rowid)
				((and (eql (get :affinity col) :real) (num? v) (not (fixed? v))) (n2d v))
				(:t v)))
		vals (get :cols info)))

(defun sqlite-check-row (db entry rowid vals old_rowid)
	; (sqlite-check-row db entry rowid values old_rowid) -> values
	;NOT NULL and the unique keys checked for a row about to be stored, the
	;row it replaces, if any, of old_rowid
	(defq info (get :info entry))
	(each (lambda (col v)
			(and (get :notnull col) (nil? v) (/= (!) (ifn (get :ipk info) -1))
				(throw (cat "SQLite NOT NULL constraint failed: " (get :name info) "." (get :name col) " !") v)))
		(get :cols info) vals)
	(each (lambda ((cols set))
			(and (defq k (sqlite-key-str (sqlite-key-values cols rowid vals)))
				(defq at (. set :find k))
				(nql at old_rowid)
				(throw (cat "SQLite UNIQUE constraint failed: " (get :name info) " !")
					(sqlite-key-values cols rowid vals))))
		(sqlite-uniques db entry))
	vals)

(defun sqlite-keys-out (db entry rowid vals)
	; (sqlite-keys-out db entry rowid values)
	(each (lambda ((cols set))
			(if (defq k (sqlite-key-str (sqlite-key-values cols rowid vals))) (. set :erase k)))
		(sqlite-uniques db entry)))

(defun sqlite-keys-in (db entry rowid vals)
	; (sqlite-keys-in db entry rowid values)
	(each (lambda ((cols set))
			(if (defq k (sqlite-key-str (sqlite-key-values cols rowid vals))) (. set :insert k rowid)))
		(sqlite-uniques db entry)))

(defun sqlite-row-at (rows rowid)
	; (sqlite-row-at rows rowid) -> idx
	;where a rowid is or goes, by halves
	(defq lo 0 hi (length rows))
	(while (< lo hi)
		(defq mid (>> (+ lo hi) 1))
		(if (< (first (elem-get rows mid)) rowid) (setq lo (inc mid)) (setq hi mid)))
	lo)

(defun sqlite-put-row (rows rowid vals)
	; (sqlite-put-row rows rowid values) -> rows
	(defq i (sqlite-row-at rows rowid) n (length rows))
	(cond
		((= i n) (push rows (list rowid vals)))
		((= (first (elem-get rows i)) rowid) (throw "SQLite rowid not unique !" rowid))
		(:t (push rows :nil)
			(defq j n)
			(while (> j i) (elem-set rows j (elem-get rows (dec j))) (setq j (dec j)))
			(elem-set rows i (list rowid vals)))))

;;;;;;;;;;;;;
; committing
;;;;;;;;;;;;;

(defun sqlite-index-entries (entry cols descs)
	; (sqlite-index-entries entry positions descs) -> (payload ...)
	;an index's entries made from its table's rows, in its order: each a key
	;whose bytes sort as it does, its place after it, sorted by (cmp)
	(defq keys (map (lambda ((rowid vals)) (push (sqlite-key-values cols rowid vals) rowid))
			(get :rows entry))
		sorted (sort (map (# (cat (sqlite-sort-key %0 descs) (char-be (!) 4))) keys) (const cmp)))
	(map (# (sqlite-record-str (elem-get keys (code-be %0 4 (- (length %0) 4))))) sorted))

(defun sqlite-build (db)
	; (sqlite-build db) -> (schema file)
	;the whole file as it is to be: each tree of the schema rebuilt in turn,
	;the schema's own last, on page 1
	(defq data (get :data db) ps (get :ps db) u (get :u db) pages (list "")
		schema (map (lambda ((rowid rec)) (list rowid (cat rec))) (get :schema db))
		dirty (map (# (get :name %0)) (filter (# (get :dirty %0)) (get :tables db))))
	(each (lambda ((rowid rec))
			(bind '(kind name tname root &ignore) rec)
			(when (/= root 0)
				(defq changed (some (# (sqlite-name= %0 tname)) dirty))
				(elem-set rec 3 (cond
					((and changed (eql kind "table"))
						(sqlite-build-table pages ps u
							(map (lambda ((rowid vals)) (list rowid (sqlite-record-str vals)))
								(get :rows (sqlite-table-entry db tname))) :nil))
					((and changed (eql kind "index"))
						(bind '(& cols descs &ignore) (some (# (if (sqlite-name= (first %0) name) %0))
							(sqlite-index-infos db tname)))
						(sqlite-build-index pages ps u
							(sqlite-index-entries (sqlite-table-entry db tname) cols descs) :nil))
					((< root 0) (throw "SQLite new tree with no rows !" name))
					((find (get-ubyte data (if (= root 1) +sqlite_header_size (* (dec root) ps)))
							(list +sqlite_table_leaf +sqlite_table_interior))
						(sqlite-build-table pages ps u (sqlite-tree data ps u root) :nil))
					((sqlite-build-index pages ps u (sqlite-tree data ps u root) :nil))))))
		schema)
	(sqlite-build-table pages ps u
		(map (lambda ((rowid rec)) (list rowid (sqlite-record-str rec))) schema) :t)
	(defq file (apply (const cat) pages))
	(list schema (cat (sqlite-header-str (get :head db) ps (get :reserved db) (length pages)
			(inc (get :counter db)) (inc (get :cookie db)))
		(slice file +sqlite_header_size -1))))

(defun sqlite-commit (db)
	; (sqlite-commit db)
	;the changes written, under the write lock, whole beside the file and
	;renamed over it, or by the copy and its mark on a host with no rename
	(when (and (get :dirty db) (= (get :tx db) 0))
		(defq path (get :path db) old (get :data db))
		(bind '(schema file) (sqlite-build db))
		(sqlite-locked path +lock_mode_write)
		(defq head (sqlite-head-of path) fault (cond
			((and old (not (eql head (slice old 0 +sqlite_header_size))))
				"SQLite file changed since it was read !")
			((and (not old) head (nempty? head))
				"SQLite file made since it was opened !")))
		(when fault
			(lock-release-rpc path)
			(throw fault path))
		(save file (defq tmp (cat path "-cltmp")))
		(unless (pii-rename tmp path)
			(pii-remove tmp)
			(when old
				(save old (cat path "-clbak"))
				(save "" (cat path "-clok")))
			(save file path)
			(when old
				(pii-remove (cat path "-clok"))
				(pii-remove (cat path "-clbak"))))
		(lock-release-rpc path)
		(def db :data file :head (slice file 0 +sqlite_header_size) :schema schema
			:counter (inc (get :counter db)) :cookie (inc (get :cookie db)) :dirty :nil)
		(each (# (def %0 :dirty :nil)) (get :tables db))))

(defun sqlite-changed (db entry)
	; (sqlite-changed db entry)
	(def entry :dirty :t)
	(def db :dirty :t)
	(sqlite-commit db))

(defun sqlite-forget (db)
	; (sqlite-forget db)
	;all not committed let go of, the schema read again from the file
	(def db :tables (list) :dirty :nil :schema
		(if (defq data (get :data db))
			(map (lambda ((rowid payload)) (list rowid (sqlite-record payload)))
				(sqlite-tree data (get :ps db) (get :u db) 1))
			(list))))

;;;;;;;;;;;;;
; options
;;;;;;;;;;;;;

(defun sqlite-opt (opts key &optional default)
	; (sqlite-opt opts key [default]) -> value
	(if (defq i (find key opts)) (elem-get opts (inc i)) default))

;;;;;;;;;;;
; the API
;;;;;;;;;;;

(defun sql-open (path)
	; (sql-open path) -> db
	;a database, the file read if there is one, else a new one made by the
	;first change, of 4096 byte pages
	(unless (str? path) (throw "(sql-open path) path not a str !" path))
	(sqlite-recover path)
	(if (> (ifn (sqlite-size (cat path "-journal")) 0) 0)
		(throw "SQLite file has a hot journal, open it with sqlite3 first !" path))
	(if (> (ifn (sqlite-size (cat path "-wal")) 0) 0)
		(throw "SQLite file has a live WAL, checkpoint it with sqlite3 first !" path))
	(sqlite-locked path +lock_mode_read)
	(defq data (load path))
	(lock-release-rpc path)
	(def (defq db (env 1)) :path path :tx 0 :readonly :nil :parsed (Fmap +sqlite_buckets))
	(cond
		((and data (nempty? data))
			(bind '(ps reserved & counter cookie format & vacuum) (sqlite-header data))
			(def db :data data :head (slice data 0 +sqlite_header_size) :ps ps
				:reserved reserved :u (- ps reserved) :counter counter :cookie cookie)
			(cond
				((/= vacuum 0) (def db :readonly "an auto-vacuum file"))
				((/= format 4) (def db :readonly "a schema format before 4"))))
		(:t (def db :data :nil :head :nil :ps +sqlite_new_page :reserved 0
				:u +sqlite_new_page :counter 0 :cookie 0)))
	(sqlite-forget db)
	db)

(defun sql-close (db)
	; (sql-close db) -> :t
	(if (> (get :tx db) 0) (throw "(sql-close db) inside a transaction !" (get :path db)))
	(sqlite-commit db)
	:t)

(defun sql-tables (db)
	; (sql-tables db) -> (name ...)
	;the tables of the database, not SQLite's own
	(reduce (lambda (out (& (kind name &ignore)))
			(if (and (eql kind "table") (not (starts-with "sqlite_" name))) (push out name) out))
		(get :schema db) (list)))

(defun sql-indexes (db table)
	; (sql-indexes db table) -> (name ...)
	(map (const first) (sqlite-index-infos db table)))

(defun sql-schema (db table)
	; (sql-schema db table) -> ((col type) ...)
	(map (# (list (get :name %0) (get :type %0))) (get :cols (get :info (sqlite-table-entry db table)))))

(defun sql-columns (db table)
	; (sql-columns db table) -> (col ...)
	(map (# (get :name %0)) (get :cols (get :info (sqlite-table-entry db table)))))

(defun sqlite-add-schema (db kind name tname sql)
	; (sqlite-add-schema db kind name table sql)
	(defq schema (get :schema db))
	(push schema (list (inc (reduce (# (max %0 (first %1))) schema 0))
		(list kind name tname -1 sql))))

(defun sqlite-exec-create-table (db sql)
	; (sqlite-exec-create-table db sql) -> :t
	(bind '(kind info) (sql-schema-sql sql))
	(unless (eql kind :table) (throw "SQLite not a CREATE TABLE !" sql))
	(defq name (get :name info))
	(when (sqlite-schema-row db name)
		(if (get :if_not info) :t (throw (cat "SQLite " name " already exists !") name)))
	(unless (sqlite-schema-row db name)
		(if (starts-with "sqlite_" name) (throw "SQLite names of sqlite_ are its own !" name))
		(if (defq why (ifn (get :readonly db) (sqlite-why info)))
			(throw (cat "SQLite can not write " name ", " why " !") (get :path db)))
		(sqlite-add-schema db "table" name name sql)
		(each (lambda (&ignore) (sqlite-add-schema db "index" (str "sqlite_autoindex_" name "_" (inc (!))) name :nil))
			(get :keys info))
		(sqlite-changed db (sqlite-table-entry db name)))
	:t)

(defun sql-create-table (db table defs)
	; (sql-create-table db table (def ...)) -> :t
	;a table of the column definitions, each the text of one as SQL has it,
	;"id INTEGER PRIMARY KEY", "name TEXT NOT NULL"
	(sqlite-exec-create-table db (cat "CREATE TABLE " table " (" (join defs ", ") ")")))

(defun sql-drop-table (db table)
	; (sql-drop-table db table) -> :t
	(defq entry (sqlite-table-entry db table))
	(if (get :readonly db) (throw (cat "SQLite can not write, " (get :readonly db) " !") (get :path db)))
	(def db :schema (filter (# (not (sqlite-name= (third (second %0)) table))) (get :schema db))
		:tables (filter (# (nql %0 entry)) (get :tables db)) :dirty :t)
	(sqlite-commit db)
	:t)

(defun sqlite-exec-create-index (db sql)
	; (sqlite-exec-create-index db sql) -> :t
	(bind '(kind info) (sql-schema-sql sql))
	(unless (eql kind :index) (throw "SQLite not a CREATE INDEX !" sql))
	(defq name (get :name info) entry (sqlite-writable db (sqlite-table-entry db (get :table info))))
	(when (sqlite-schema-row db name)
		(if (get :if_not info) :t (throw (cat "SQLite " name " already exists !") name)))
	(unless (sqlite-schema-row db name)
		(sqlite-add-schema db "index" name (get :name entry) sql)
		(sqlite-writable db entry)
		;a unique one is checked against the rows there
		(def entry :uniques :nil)
		(when (get :unique info)
			(defq cols (map (# (sqlite-col-index (get :info entry) (first %0))) (get :cols info))
				set (Fmap +sqlite_buckets))
			(each (lambda ((rowid vals))
					(when (defq k (sqlite-key-str (sqlite-key-values cols rowid vals)))
						(when (. set :find k)
							(pop (get :schema db))
							(throw (cat "SQLite UNIQUE constraint failed: " name " !") (sqlite-key-values cols rowid vals)))
						(. set :insert k rowid)))
				(get :rows entry)))
		(sqlite-changed db entry))
	:t)

(defun sql-create-index (db table cols &rest opts)
	; (sql-create-index db table (col ...) [:unique :t :name str]) -> :t
	;an index of the columns, a col "name DESC" descending
	(sqlite-exec-create-index db (cat "CREATE " (if (sqlite-opt opts :unique) "UNIQUE " "") "INDEX "
		(sqlite-opt opts :name (cat table "_" (join (map (# (first (split %0 " "))) cols) "_")))
		" ON " table " (" (join cols ", ") ")")))

(defun sql-drop-index (db name)
	; (sql-drop-index db name) -> :t
	(defq row (sqlite-schema-row db name))
	(unless (and row (eql (first (second row)) "index"))
		(throw (cat "SQLite no such index: " name " !") name))
	(unless (elem-get (second row) 4) (throw "SQLite an index of a key can not be dropped !" name))
	(def db :schema (filter (# (nql %0 row)) (get :schema db)) :dirty :t)
	(each (# (def %0 :uniques :nil)) (get :tables db))
	(sqlite-commit db)
	:t)

(defun sqlite-full-row (info row)
	; (sqlite-full-row table_info row) -> values
	;a row given as values in column order, or as (col value) pairs, the
	;columns not named their defaults
	(defq cols (get :cols info))
	(cond
		((or (empty? row) (list?? (first row)))
			(defq vals (map (# (get :default %0)) cols))
			(each (lambda ((cname v)) (elem-set vals (sqlite-col-of info cname) v)) row)
			vals)
		((/= (length row) (length cols))
			(throw (str "SQLite " (get :name info) " has " (length cols) " columns, not "
				(length row) " !") row))
		((cat row))))

(defun sqlite-stored (info vals)
	; (sqlite-stored table_info values) -> (rowid values)
	;the values as stored, each column's affinity applied, the INTEGER
	;PRIMARY KEY taken out as the rowid, :nil if none given
	(defq ipk (get :ipk info) rowid :nil
		vals (map (lambda (v col) (sqlite-affinity (get :affinity col) v)) vals (get :cols info)))
	(when ipk
		(setq rowid (elem-get vals ipk))
		(and rowid (or (not (num? rowid)) (fixed? rowid))
			(throw "SQLite datatype mismatch, an INTEGER PRIMARY KEY not an integer !" rowid))
		(elem-set vals ipk :nil))
	(list rowid vals))

(defun sql-insert (db table row)
	; (sql-insert db table row) -> rowid
	;a row of values in column order, or of (col value) pairs
	(defq entry (sqlite-writable db (sqlite-table-entry db table)) info (get :info entry)
		rows (get :rows entry))
	(bind '(rowid vals) (sqlite-stored info (sqlite-full-row info row)))
	(unless rowid
		(setq rowid (if (empty? rows) 1 (inc (first (last rows)))))
		(if (< rowid 1) (throw "SQLite no rowid left !" table)))
	(and (< (defq i (sqlite-row-at rows rowid)) (length rows)) (= (first (elem-get rows i)) rowid)
		(throw (cat "SQLite UNIQUE constraint failed: " table " rowid !") rowid))
	(sqlite-check-row db entry rowid vals :nil)
	(sqlite-put-row rows rowid vals)
	(sqlite-keys-in db entry rowid vals)
	(sqlite-changed db entry)
	rowid)

(defun sqlite-shape (info out opts)
	; (sqlite-shape table_info ((rowid row) ...) opts) -> (row ...)
	;the rows selected put in order, cut to the limit, and the columns picked
	(defq order (sqlite-opt opts :order) limit (sqlite-opt opts :limit)
		offset (sqlite-opt opts :offset 0) cols (sqlite-opt opts :columns)
		picks (if cols (map (# (sqlite-col-of info %0)) cols)))
	(when order
		(defq at (sqlite-col-of info order) desc (sqlite-opt opts :desc))
		(setq out (sort out (lambda ((ra a) (rb b))
			(defq c (if (= at -1) (- ra rb) (sqlite-compare (elem-get a at) (elem-get b at))))
			(if desc (neg c) c)))))
	(if (or (> offset 0) limit)
		(setq out (slice out (min offset (length out))
			(if limit (min (length out) (+ offset limit)) (length out)))))
	(map (lambda ((rowid row))
			(if picks (map (# (if (= %0 -1) rowid (elem-get row %0))) picks) row))
		out))

(defun sqlite-moved (db entry rows rowid vals new)
	; (sqlite-moved db entry rows rowid values row) -> (rowid values)
	;a row changed to the new, checked, its keys moved
	(bind '(new_rowid new_vals) (sqlite-stored (get :info entry) new))
	(setd new_rowid rowid)
	(and (/= new_rowid rowid)
		(< (defq i (sqlite-row-at rows new_rowid)) (length rows))
		(= (first (elem-get rows i)) new_rowid)
		(throw (cat "SQLite UNIQUE constraint failed: " (get :name entry) " rowid !") new_rowid))
	(sqlite-keys-out db entry rowid vals)
	(sqlite-check-row db entry new_rowid new_vals rowid)
	(sqlite-keys-in db entry new_rowid new_vals)
	(list new_rowid new_vals))

;the functions below call a caller's function, and a name of theirs is
;what it finds of that name before the caller's own, so theirs are named
;sqlite_ and nothing else

(defun sql-select (sqlite_db sqlite_table &rest sqlite_opts)
	; (sql-select db table [:columns (col ...) :where fn :order col :desc :t :limit n :offset n]) -> (row ...)
	;the rows of a table the where function, given a row of all the columns,
	;gives other than :nil for, in rowid order or by the column, the columns
	;asked for, rowid among them if no column is so named
	(defq sqlite_info (get :info (defq sqlite_entry (sqlite-table-entry sqlite_db sqlite_table)))
		sqlite_where (sqlite-opt sqlite_opts :where)
		sqlite_out (reduce (lambda (sqlite_out (sqlite_rowid sqlite_vals))
				(defq sqlite_row (sqlite-user-row sqlite_info sqlite_rowid sqlite_vals))
				(if (or (not sqlite_where) (sqlite_where sqlite_row))
					(push sqlite_out (list sqlite_rowid sqlite_row))
					sqlite_out))
			(get :rows sqlite_entry) (list)))
	(sqlite-shape sqlite_info sqlite_out sqlite_opts))

(defun sql-update (sqlite_db sqlite_table sqlite_sets &rest sqlite_opts)
	; (sql-update db table ((col value) ...) [:where fn :rowids fset]) -> n
	;each row the where function gives other than :nil for set so, a value
	;that is a function given the row as it was, how many rows. All or none.
	;With rowids only the rows of those
	(defq sqlite_entry (sqlite-writable sqlite_db (sqlite-table-entry sqlite_db sqlite_table))
		sqlite_info (get :info sqlite_entry) sqlite_where (sqlite-opt sqlite_opts :where)
		sqlite_rowids (sqlite-opt sqlite_opts :rowids)
		sqlite_rows (get :rows sqlite_entry) sqlite_saved (cat sqlite_rows) sqlite_n 0
		sqlite_sets (map (lambda ((cname v)) (list (sqlite-col-of sqlite_info cname) v)) sqlite_sets))
	(each (# (if (= (first %0) -1) (throw "SQLite set the INTEGER PRIMARY KEY, not the rowid !" sqlite_table)))
		sqlite_sets)
	(catch
		(each (lambda ((sqlite_rowid sqlite_vals))
				(defq sqlite_row (sqlite-user-row sqlite_info sqlite_rowid sqlite_vals))
				(when (and (or (not sqlite_rowids) (. sqlite_rowids :find sqlite_rowid))
						(or (not sqlite_where) (sqlite_where sqlite_row)))
					(defq sqlite_new (cat sqlite_row))
					(each (lambda ((sqlite_at sqlite_v))
							(elem-set sqlite_new sqlite_at
								(if (or (func? sqlite_v) (list?? sqlite_v)) (sqlite_v sqlite_row) sqlite_v)))
						sqlite_sets)
					(elem-set sqlite_rows (!)
						(sqlite-moved sqlite_db sqlite_entry sqlite_rows sqlite_rowid sqlite_vals sqlite_new))
					(setq sqlite_n (inc sqlite_n))))
			sqlite_rows)
		(progn
			(def sqlite_entry :rows sqlite_saved :uniques :nil)
			:nil))
	(when (> sqlite_n 0)
		(def sqlite_entry :rows (sort sqlite_rows (lambda (a b) (- (first a) (first b)))))
		(sqlite-changed sqlite_db sqlite_entry))
	sqlite_n)

(defun sql-delete (sqlite_db sqlite_table &rest sqlite_opts)
	; (sql-delete db table [:where fn :rowids fset]) -> n
	(defq sqlite_entry (sqlite-writable sqlite_db (sqlite-table-entry sqlite_db sqlite_table))
		sqlite_info (get :info sqlite_entry) sqlite_where (sqlite-opt sqlite_opts :where)
		sqlite_rowids (sqlite-opt sqlite_opts :rowids) sqlite_rows (get :rows sqlite_entry)
		sqlite_kept (catch (filter (lambda ((sqlite_rowid sqlite_vals))
					(or (and sqlite_rowids (not (. sqlite_rowids :find sqlite_rowid)))
						(and sqlite_where
							(not (sqlite_where (sqlite-user-row sqlite_info sqlite_rowid sqlite_vals))))))
				sqlite_rows)
			(progn (def sqlite_entry :uniques :nil) :nil))
		sqlite_n (- (length sqlite_rows) (length sqlite_kept)))
	(when (> sqlite_n 0)
		(def sqlite_entry :rows sqlite_kept :uniques :nil)
		(sqlite-changed sqlite_db sqlite_entry))
	sqlite_n)

(defun sql-tx (sqlite_db sqlite_thunk)
	; (sql-tx db thunk) -> what the thunk gives
	;the changes the thunk makes committed together when it returns, none of
	;them if it throws, the error then going on up. A tx in a tx is part of it
	(def sqlite_db :tx (inc (get :tx sqlite_db)))
	(defq sqlite_result (catch (sqlite_thunk)
		(progn
			(def sqlite_db :tx 0)
			(sqlite-forget sqlite_db)
			:nil)))
	(def sqlite_db :tx (dec (get :tx sqlite_db)))
	(sqlite-commit sqlite_db)
	sqlite_result)

(defun sql-begin (db)
	; (sql-begin db) -> db
	;a transaction begun, as (sql-tx) begins one, ended by (sql-commit) or
	;(sql-rollback)
	(def db :tx (inc (get :tx db)))
	db)

(defun sql-commit (db)
	; (sql-commit db) -> db
	;a transaction ended, the changes written when it is the outermost
	(if (<= (get :tx db) 0) (throw "(sql-commit db) no transaction !" (get :path db)))
	(def db :tx (dec (get :tx db)))
	(sqlite-commit db)
	db)

(defun sql-rollback (db)
	; (sql-rollback db) -> db
	;every transaction ended, none of their changes kept
	(def db :tx 0)
	(sqlite-forget db)
	db)

(defun sql-rowid (db table rowid)
	; (sql-rowid db table rowid) -> :nil | row
	;the row of the rowid, found by halves
	(defq entry (sqlite-table-entry db table) rows (get :rows entry)
		i (sqlite-row-at rows rowid))
	(and (< i (length rows)) (= (first (elem-get rows i)) rowid)
		(sqlite-user-row (get :info entry) rowid (second (elem-get rows i)))))

(defun sql-integrity (db)
	; (sql-integrity db) -> :t | str
	;the file as read: its trees walked, each table's rows read, each index's
	;entries as many as its table's rows and in order
	(defq data (get :data db) fault :nil)
	(when data
		(catch
			(each (lambda ((rowid (kind name tname root sql)))
					(when (and (> root 0) (not fault))
						(defq entries (sqlite-tree data (get :ps db) (get :u db) root))
						(cond
							((and (eql kind "table") (find (get-ubyte data
										(if (= root 1) +sqlite_header_size (* (dec root) (get :ps db))))
									(list +sqlite_table_leaf +sqlite_table_interior)))
								(defq last_rowid :nil)
								(each (lambda ((rowid payload))
										(sqlite-record payload)
										(and last_rowid (>= last_rowid rowid)
											(setq fault (cat "rowids out of order in " name)))
										(setq last_rowid rowid))
									entries))
							((eql kind "index")
								(defq count (length (get :rows (sqlite-table-entry db tname))))
								(if (/= count (length entries))
									(setq fault (cat "index " name " has " (length entries)
										" entries, its table " count " rows")))))))
				(get :schema db))
			(progn (setq fault _) :t)))
	(ifn fault :t (str fault)))

(export-symbols '(sql-open sql-close sql-tables sql-indexes sql-schema sql-columns
	sql-create-table sql-drop-table sql-create-index sql-drop-index sql-insert
	sql-select sql-update sql-delete sql-tx sql-begin sql-commit sql-rollback
	sql-rowid sql-integrity
	sqlite-affinity sqlite-text-number sqlite-exec-create-table sqlite-exec-create-index
	sqlite-table-entry sqlite-col-of sqlite-col-index sqlite-user-row sqlite-name=))
(env-pop)
