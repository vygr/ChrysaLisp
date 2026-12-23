;assures lib/sqlite/parse
;the SQLite file format, lib/sqlite/format.inc: varints, records and serial
;types, b-trees read in order and built dense, against files sqlite3 made
(import "lib/sqlite/format.inc")
(import "lib/sqlite/parse.inc")
(import "lib/consts/numbers.inc")

(report-header "SQLite: varints")

(defun hex-str (h)
	(hex-decode h))

(test-cases
	(sqlite-varint-str 0) (hex-str "00")
	(sqlite-varint-str 127) (hex-str "7f")
	(sqlite-varint-str 128) (hex-str "8100")
	(sqlite-varint-str 16383) (hex-str "ff7f")
	(sqlite-varint-str 16384) (hex-str "818000")
	(sqlite-varint-str 0xffffffffffffff) (hex-str "ffffffffffffff7f")
	(sqlite-varint-str 0x100000000000000) (hex-str "80c080808080808000")
	(sqlite-varint-str -1) (hex-str "ffffffffffffffffff")
	(sqlite-varint-str 0x7fffffffffffffff) (hex-str "bfffffffffffffffff")
	(sqlite-varint-size 0) 1
	(sqlite-varint-size 128) 2
	(sqlite-varint-size 0xffffffffffffff) 8
	(sqlite-varint-size -1) 9)

(assert-true "varints round trip" (every (lambda (v)
		(bind '(back at) (sqlite-varint (cat "x" (sqlite-varint-str v) "y") 1))
		(and (= back v) (= at (inc (sqlite-varint-size v)))))
	(list 0 1 127 128 240 2287 2288 16383 16384 0x1fffff 0x200000 0xfffffff
		0x10000000 0xffffffffffffff 0x100000000000000 0x7fffffffffffffff -1 -128
		-9223372036854775808)))

(report-header "SQLite: records")
(defq +sq_1_5 (n2d 1.5) +sq_9007199254740992 (n2d 9007199254740992))

(defq all_kinds (list :nil 0 1 -1 127 -128 128 32767 -32769 8388607 -8388609
	2147483647 -2147483649 140737488355327 -140737488355329 9223372036854775807
	-9223372036854775808 +sq_1_5 (str-to-double "-1e300") "" "héllo"
	(push (bytes) (hex-str "00ff10")) (bytes)))

(assert-list-eq "record round trip" all_kinds (sqlite-record (sqlite-record-str all_kinds)))
(assert-eq "record of integers by size" (hex-str "0a080901020304050601ff0080ff7fffff7fffffffff7fffffff000080000000000080")
	(sqlite-record-str (list 0 1 -1 128 -32769 -8388609 -2147483649 140737488355328 -128)))
(assert-eq "record text and blob" (hex-str "03110e6869ff") (sqlite-record-str (list "hi" (push (bytes) (hex-str "ff")))))
(assert-eq "record fixed as double" (sqlite-record-str (list +sq_1_5)) (sqlite-record-str (list 1.5)))
(assert-eq "record float as double" (sqlite-record-str (list +double_-1/4)) (sqlite-record-str (list +float_-1/4)))
(assert-eq "record of no values" (hex-str "01") (sqlite-record-str (list)))
(assert-list-eq "record of none read" '() (sqlite-record (hex-str "01")))
(assert-eq "record a sym as text" (sqlite-record-str (list ":t")) (sqlite-record-str (list :t)))
(assert-error "record of a list" (sqlite-record-str (list (list 1))) "(sqlite-record-str (value ...)) wrong_types")
(assert-error "reserved serial type" (sqlite-record (hex-str "020a")) "(sqlite-record str) wrong_types")
(assert-error "record past its end" (sqlite-record (hex-str "0204ff")) "(sqlite-record str) wrong_types")
(assert-error "record header past its end" (sqlite-record (hex-str "05")) "(sqlite-record str) wrong_types")
(assert-error "record text past its end" (sqlite-record (hex-str "0215")) "(sqlite-record str) wrong_types")

(test-cases
	(sqlite-compare :nil 0) -1
	(sqlite-compare 1 +double_1) 0
	(sqlite-compare +double_1/2 1) -1
	(sqlite-compare 9007199254740993 +sq_9007199254740992) 1
	(sqlite-compare +sq_9007199254740992 9007199254740992) 0
	(sqlite-compare 99 "1") -1
	(sqlite-compare "b" "a") 1
	(sqlite-compare "z" (bytes)) -1
	(sqlite-compare-list (list 1 "a") (list 1 "b")) -1
	(sqlite-compare-list (list 1 "a") (list 1 "b") (list :nil :t)) 1
	(sqlite-compare-list (list 1) (list 1 2)) -1)

(report-header "SQLite: header and payload")

(defq kinds (load "tests/db/data/kinds.db") big (load "tests/db/data/big.db"))

;the macOS sqlite3 that made these keeps 12 bytes at the end of each page
(assert-list-eq "kinds.db header" '(512 12 2 12 1 4 1 0) (sqlite-header kinds))
(assert-error "no magic" (sqlite-header (cat "SQLite format 2" (slice kinds 15 -1))) "SQLite file has no magic")
(test-cases
	(sqlite-local 500 465 :t) 465
	(sqlite-local 500 466 :t) 38
	(sqlite-local 500 99 :nil) 99
	(sqlite-local 500 100 :nil) 38
	(sqlite-local 4096 5000 :t) 908)
;the cells of a level, its pointer and at least 4 bytes the room of each
(assert-list-eq "cells of a table" (list (list (hex-str "0101ab") (hex-str "02822cffff")) '(6 7))
	(sqlite-cells 500 (list (list 1 (hex-str "ab")) (list 300 (hex-str "ffff"))) :t))
(assert-list-eq "cells of an index" (list (list (hex-str "0161") (hex-str "026263")) '(6 6))
	(sqlite-cells 500 (list "a" "bc") :nil))
(assert-list-eq "cells of a table to its limit" '(470) (second (sqlite-cells 500 (list (list 1 (pad "" 465 "x"))) :t)))
(assert-eq "cells of a table past it" :nil (sqlite-cells 500 (list (list 1 (pad "" 466 "x"))) :t))
(assert-eq "cells of an index past it" :nil (sqlite-cells 500 (list (pad "" 100 "x")) :nil))
(assert-error "cells of a table not of rowids" (sqlite-cells 500 (list (list "x" "y")) :t) "(sqlite-cells usable entries table) wrong_types")

(report-header "SQLite: reading what sqlite3 wrote")

(defq schema (sqlite-tree kinds 512 500 1) rows (sqlite-tree kinds 512 500 2))
;a leaf page read natively, a page past the file, of a file too short or
;not a leaf left to the Lisp, as is a leaf with a payload overflowing
(defq leaf (sqlite-leaf (list) kinds 512 500 2))
(assert-true "a leaf read natively, its rowids and payloads"
	(and (= (length leaf) (length rows)) (every (lambda ((r p) (rr pp)) (and (= r rr) (eql p pp))) leaf rows)))
(assert-eq "a page past the file" :nil (sqlite-leaf (list) kinds 512 500 9))
(assert-eq "a file too short" :nil (sqlite-leaf (list) "short" 512 500 1))
(assert-eq "page 1, past the file's header, the schema's one table" 1 (length (sqlite-leaf (list) kinds 512 500 1)))
(assert-true "a leaf with a payload overflowing is the Lisp's"
	(some (# (and (= (get-ubyte big (* (dec %0) 512)) 13) (not (sqlite-leaf (list) big 512 500 %0)))) (map! (# (inc (!))) '() 0 (/ (length big) 512))))
(assert-list-eq "kinds.db schema" '("table" "t" "t" 2
		"CREATE TABLE t (id INTEGER PRIMARY KEY, i INT, r REAL, s TEXT, b BLOB, n)")
	(sqlite-record (second (first schema))))
(assert-eq "kinds.db rows" 11 (length rows))
(assert-list-eq "kinds.db rowids" '(1 2 3 4 5 6 7 8 9 10 11) (map (const first) rows))
(assert-list-eq "kinds.db row 1" (list :nil 0 +sq_1_5 "hello" (push (bytes) (hex-str "00ff10")) :nil)
	(sqlite-record (second (first rows))))
(assert-list-eq "kinds.db row 3" (list :nil -1 0 "héllo" (push (bytes) "A") "x")
	(sqlite-record (second (third rows))))
(assert-list-eq "kinds.db ints" '(127 128 32767 32768 8388608 2147483647 140737488355327 9223372036854775807)
	(map! (# (second (sqlite-record (second %0)))) (list rows) 3 -1))
(assert-list-eq "kinds.db more ints" (list +double_1 128 -129 8388607 -8388609 2147483648 140737488355328 -9223372036854775808)
	(map! (# (last (sqlite-record (second %0)))) (list rows) 3 -1))
(assert-eq "kinds.db 1e300" (str-to-double "1e300") (third (sqlite-record (second (elem-get rows 3)))))

(defq big_schema (map (# (sqlite-record (second %0))) (sqlite-tree big 512 500 1)))
(defun big-root (name) (elem-get (some (# (if (eql (second %0) name) %0)) big_schema) 3))
(defq people (sqlite-tree big 512 500 (big-root "p"))
	names (sqlite-tree big 512 500 (big-root "sqlite_autoindex_p_1"))
	ages (sqlite-tree big 512 500 (big-root "p_age"))
	keyed (sqlite-tree big 512 500 (big-root "w")))
(assert-eq "big.db rows, a range deleted" 349 (length people))
(assert-true "big.db rowids in order" (every (# (< (first %0) (first %1))) people (slice people 1 -1)))
(assert-list-eq "big.db long note, overflow" (list 400 "name400" 40 (pad "" 1200 "z"))
	(progn (defq r (sqlite-record (second (last people))))
		(list (first (last people)) (second r) (third r) (elem-get r 3))))
(assert-eq "big.db unique index entries" 349 (length names))
(assert-true "big.db unique index in order" (every
	(# (< (sqlite-compare-list (sqlite-record %0) (sqlite-record %1)) 0)) names (slice names 1 -1)))
(assert-true "big.db DESC index in order" (every
	(# (< (sqlite-compare-list (sqlite-record %0) (sqlite-record %1) '(:t :nil :nil)) 0)) ages (slice ages 1 -1)))
(assert-list-eq "big.db index entry" '("name1" 1) (sqlite-record (first names)))
(assert-eq "big.db WITHOUT ROWID rows" 100 (length keyed))
(assert-list-eq "big.db WITHOUT ROWID first" '("k1" 1) (sqlite-record (first keyed)))

(report-header "SQLite: building trees")

(defun rebuild (data)
	;every tree of the file rebuilt dense, the file it makes
	(bind '(ps reserved &ignore) (defq head (sqlite-header data)))
	(defq u (- ps reserved) pages (list "")
		schema (map (lambda ((rowid payload))
				(defq rec (sqlite-record payload) root (elem-get rec 3))
				(when (> root 0)
					(elem-set rec 3 (if (find (get-ubyte data (if (= root 1) 100 (* (dec root) ps)))
							(list +sqlite_table_leaf +sqlite_table_interior))
						(sqlite-build-table pages ps u (sqlite-tree data ps u root) :nil)
						(sqlite-build-index pages ps u (sqlite-tree data ps u root) :nil))))
				(list rowid (sqlite-record-str rec)))
			(sqlite-tree data ps u 1)))
	(sqlite-build-table pages ps u schema :t)
	(cat (sqlite-header-str (slice data 0 100) ps reserved (length pages) 1 1)
		(slice (apply (const cat) pages) 100 -1)))

(defun trees (data)
	;each tree's entries in schema order, records decoded
	(bind '(ps reserved &ignore) (sqlite-header data))
	(defq u (- ps reserved))
	(map (lambda ((& payload))
			(defq root (elem-get (sqlite-record payload) 3))
			(if (> root 0) (map (# (if (list?? %0) (list (first %0) (sqlite-record (second %0))) (sqlite-record %0)))
				(sqlite-tree data ps u root))))
		(sqlite-tree data ps u 1)))

(defq big2 (rebuild big))
(assert-eq "big.db rebuilt dense, no freelist" (* 57 512) (length big2))
(assert-list-eq "big.db rebuilt reads the same" (trees big) (trees big2))
(assert-list-eq "kinds.db rebuilt reads the same" (trees kinds) (trees (rebuild kinds)))

;payloads about the overflow limits, on pages of 512 with none kept and of
;65536, and a schema too big for page 1 alone
(each (lambda ((ps lengths))
		(defq pages (list "") u ps
			entries (map (# (list (inc (!)) (sqlite-record-str (list (pad "" %0 "q"))))) lengths)
			index (sort (map (# (sqlite-record-str (list (pad "" %0 "i") (inc (!))))) lengths)
				(lambda (a b) (sqlite-compare-list (sqlite-record a) (sqlite-record b))))
			t_root (sqlite-build-table pages ps u entries :nil)
			i_root (sqlite-build-index pages ps u index :nil)
			schema (map! (lambda () (list (inc (!)) (sqlite-record-str (list "table" (str "t" (!)) "t" t_root "x"))))
				'() 0 40))
		(sqlite-build-table pages ps u schema :t)
		(defq file (cat (sqlite-header-str :nil ps 0 (length pages) 1 1) (slice (apply (const cat) pages) 100 -1)))
		(assert-list-eq (str "table payloads, pages of " ps) entries (sqlite-tree file ps u t_root))
		(assert-list-eq (str "index payloads, pages of " ps) index (sqlite-tree file ps u i_root))
		(assert-list-eq (str "schema of 40, pages of " ps) schema (sqlite-tree file ps u 1)))
	(list (list 512 (list 0 1 100 400 470 471 472 473 474 475 476 600 1000 3000 98 99 100 101 102))
		(list 65536 (list 0 65500 65501 65502 70000 200000 16000 16100))))
(defq pages (list "") entries (map! (# (list (* %0 3) (sqlite-record-str (list %0 "row")))) (list (map! (const !) '() 0 5000)))
	root (sqlite-build-table pages 512 512 entries :nil)
	pages (elem-set pages 0 (pad "" 512 "\x00"))
	file (cat (sqlite-header-str :nil 512 0 (length pages) 1 1) (slice (apply (const cat) pages) 100 -1)))
(assert-list-eq "a tree of many levels" entries (sqlite-tree file 512 512 root))

(report-header "SQLite: schema SQL")

(bind '(kind info) (sql-schema-sql "CREATE TABLE p (id INTEGER PRIMARY KEY, name TEXT UNIQUE, age INT, note TEXT)"))
(assert-eq "table kind" :table kind)
(assert-eq "rowid alias" 0 (get :ipk info))
(assert-list-eq "affinities" '(:integer :text :integer :text) (map (# (get :affinity %0)) (get :cols info)))
(assert-list-eq "keys" '((:unique (("name" :nil :nil)))) (get :keys info))
(bind '(kind info) (sql-schema-sql {create table if not exists "odd name" (a varchar(10, 2) not null default 'x''y', b double default -1.5, c default (7), [d e] numeric, primary key (a, b), unique(b), check (a > 0)) -- hi}))
(assert-eq "quoted name" "odd name" (get :name info))
(assert-list-eq "names" '("a" "b" "c" "d e") (map (# (get :name %0)) (get :cols info)))
(assert-list-eq "types" '("varchar(10,2)" "double" "" "numeric") (map (# (get :type %0)) (get :cols info)))
(assert-list-eq "defaults" (list "x'y" (const (n2d -1.5)) 7 :nil) (map (# (get :default %0)) (get :cols info)))
(assert-list-eq "not null" '(:t :nil :nil :nil) (map (# (get :notnull %0)) (get :cols info)))
(assert-eq "check" :t (get :check info))
(assert-eq "no rowid alias of two" :nil (get :ipk info))
(assert-eq "table keys" 2 (length (get :keys info)))
(bind '(kind info) (sql-schema-sql "CREATE TABLE w (k TEXT PRIMARY KEY, v) WITHOUT ROWID"))
(assert-eq "without rowid" :t (get :without_rowid info))
(bind '(kind info) (sql-schema-sql "CREATE TABLE d (x INTEGER PRIMARY KEY DESC)"))
(assert-eq "INTEGER PRIMARY KEY DESC no alias" :nil (get :ipk info))
(bind '(kind info) (sql-schema-sql "CREATE UNIQUE INDEX i ON t (a DESC, b COLLATE nocase) WHERE a > 1"))
(assert-list-eq "index columns" '(("a" :t :nil) ("b" :nil "NOCASE")) (get :cols info))
(assert-list-eq "index unique, partial" '(:t :t) (list (get :unique info) (get :where info)))
(test-cases
	(sql-affinity "INTEGER") :integer
	(sql-affinity "BIGINT") :integer
	(sql-affinity "VARCHAR(10)") :text
	(sql-affinity "CLOB") :text
	(sql-affinity "") :blob
	(sql-affinity "DOUBLE PRECISION") :real
	(sql-affinity "FLOATING POINT") :integer
	(sql-affinity "DECIMAL(10,5)") :numeric)
(assert-error "string not closed" (sql-tokens "SELECT 'abc") "SQL string not closed")
(assert-error "blob not hex" (sql-tokens "x'zz'") "SQL blob not hex")

(report-header "SQLite: keys sorted by their bytes")

(defq mixed (list :nil 0 -1 1 +double_1/2 +double_-1/2 (str-to-double "-1e300") (str-to-double "1e300")
	9223372036854775807 -9223372036854775808 9007199254740993 +sq_9007199254740992 +double_2
	"" "a" "ab" "a\x00b" "b" "\xff" (bytes) (push (bytes) "\x00") (push (bytes) "a")))
(defq pairs (reduce (lambda (out a) (reduce (lambda (out b) (push out (list a b))) mixed out)) mixed (list)))
(assert-true "the bytes sort as the values" (every (lambda ((a b))
		(defq c (sqlite-compare a b) k (cmp (sqlite-sort-key (list a)) (sqlite-sort-key (list b))))
		(cond ((< c 0) (< k 0)) ((> c 0) (> k 0)) ((= k 0))))
	pairs))
(assert-true "of two columns, the second DESC" (every (lambda ((a b))
		(defq c (sqlite-compare-list (list 1 a) (list 1 b) '(:nil :t))
			k (cmp (sqlite-sort-key (list 1 a) '(:nil :t)) (sqlite-sort-key (list 1 b) '(:nil :t))))
		(cond ((< c 0) (< k 0)) ((> c 0) (> k 0)) ((= k 0))))
	pairs))
(assert-true "-0.0 is 0.0" (eql (sqlite-sort-key (list +double_0)) (sqlite-sort-key (list (neg +double_0)))))
(assert-true "an integer is its double" (eql (sqlite-sort-key (list 2)) (sqlite-sort-key (list +double_2))))
