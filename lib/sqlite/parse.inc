;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; SQL text
;
; The tokens of SQL, and the CREATE TABLE and CREATE INDEX a database's
; schema holds, read into what the library needs of them: the columns, their
; declared types and affinities, the primary key and what is unique, and an
; index's columns. What this library can not keep to, a CHECK, a collation
; but BINARY, an index of an expression or of part of a table, is noted, so
; the writer refuses that table rather than write what lies.
;
; A token is (kind value start end): :id a bare word, :qid a quoted name,
; :num a number, :str a string, :blob a blob, :param a ?, :op the rest, and
; where it starts and ends in the text.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;module
(env-push)

(defq +sql_space (const (cat " \t\r\n" (char 12) (char 11)))
	+sql_digits "0123456789" +sql_hex "0123456789abcdefABCDEF"
	+sql_ops2 ''("<=" ">=" "<>" "!=" "==" "||" "<<" ">>")
	+sql_ops1 "(),;.*=<>+-/%&|~")

(defun sql-id-char? (c)
	; (sql-id-char? char) -> :t | :nil
	(defq n (code c))
	(or (<= 0x61 n 0x7a) (<= 0x41 n 0x5a) (<= 0x30 n 0x39)
		(= n 0x5f) (= n 0x24) (>= n 0x80)))

(defun sql-tokens (text)
	; (sql-tokens str) -> ((kind value start end) ...)
	(defq out (list) i 0 n (length text) params 0)
	(while (< i n)
		(defq start i made (length out) c (elem-get text i) c2 (if (< (inc i) n) (elem-get text (inc i)) " "))
		(cond
			((find c +sql_space) (setq i (inc i)))
			((and (eql c "-") (eql c2 "-"))
				(setq i (ifn (find "\n" text i) n (find "\n" text i))))
			((and (eql c "/") (eql c2 "*"))
				(defq e (+ i 2))
				(until (or (>= e (dec n)) (and (eql (elem-get text e) "*") (eql (elem-get text (inc e)) "/")))
					(setq e (inc e)))
				(setq i (min n (+ e 2))))
			((and (find c "xX") (eql c2 "'"))
				(defq e (find "'" text (+ i 2)))
				(unless e (throw "SQL blob not closed !" (slice text i n)))
				(defq hex (slice text (+ i 2) e))
				(unless (and (even? (length hex)) (every (# (find %0 +sql_hex)) hex))
					(throw "SQL blob not hex !" hex))
				(push out (list :blob (push (bytes) (hex-decode hex))))
				(setq i (inc e)))
			((or (find c +sql_digits) (and (eql c ".") (find c2 +sql_digits)))
				(defq e i real :nil)
				(cond
					((and (eql c "0") (find c2 "xX"))
						(setq e (+ i 2))
						(while (and (< e n) (find (elem-get text e) +sql_hex)) (setq e (inc e))))
					(:t (while (and (< e n) (find (elem-get text e) +sql_digits)) (setq e (inc e)))
						(when (and (< e n) (eql (elem-get text e) "."))
							(setq real :t e (inc e))
							(while (and (< e n) (find (elem-get text e) +sql_digits)) (setq e (inc e))))
						(when (and (< e n) (find (elem-get text e) "eE"))
							(setq real :t e (inc e))
							(and (< e n) (find (elem-get text e) "+-") (setq e (inc e)))
							(while (and (< e n) (find (elem-get text e) +sql_digits)) (setq e (inc e))))))
				(defq s (slice text i e))
				(push out (list :num (if real (str-to-double s) (str-to-num s))))
				(setq i e))
			((eql c "'")
				(defq e (inc i) parts (list) open :t)
				(while open
					(unless (defq q (find "'" text e)) (throw "SQL string not closed !" (slice text i n)))
					(push parts (slice text e q))
					(if (and (< (inc q) n) (eql (elem-get text (inc q)) "'"))
						(setq e (+ q 2) parts (push parts "'"))
						(setq e (inc q) open :nil)))
				(push out (list :str (apply (const cat) parts)))
				(setq i e))
			((find c "\q`[")
				(defq close (if (eql c "[") "]" c) e (inc i) parts (list) open :t)
				(while open
					(unless (defq q (find close text e)) (throw "SQL name not closed !" (slice text i n)))
					(push parts (slice text e q))
					(if (and (nql close "]") (< (inc q) n) (eql (elem-get text (inc q)) close))
						(setq e (+ q 2) parts (push parts close))
						(setq e (inc q) open :nil)))
				(push out (list :qid (apply (const cat) parts)))
				(setq i e))
			((sql-id-char? c)
				(defq e i)
				(while (and (< e n) (sql-id-char? (elem-get text e))) (setq e (inc e)))
				(push out (list :id (slice text i e)))
				(setq i e))
			((eql c "?")
				(push out (list :param params))
				(setq params (inc params) i (inc i)))
			((and (defq op (cat c c2)) (some (# (eql %0 op)) +sql_ops2))
				(push out (list :op op))
				(setq i (+ i 2)))
			((find c +sql_ops1)
				(push out (list :op c))
				(setq i (inc i)))
			(:t (throw "SQL character not known !" (slice text i (min n (+ i 20))))))
		;a token made has where it is in the text after it
		(if (> (length out) made) (push (last out) start i)))
	out)

;;;;;;;;;;;;;
; the cursor
;;;;;;;;;;;;;

;a cursor is (tokens index text)

(defun sql-cursor (text)
	; (sql-cursor str) -> cursor
	(list (sql-tokens text) 0 text))

(defun sql-peek (p &optional ahead)
	; (sql-peek cursor [ahead]) -> :nil | token
	(defq i (+ (second p) (ifn ahead 0)) toks (first p))
	(if (< i (length toks)) (elem-get toks i)))

(defun sql-take (p)
	; (sql-take cursor) -> :nil | token
	(when (defq tok (sql-peek p))
		(elem-set p 1 (inc (second p)))
		tok))

(defun sql-done? (p)
	; (sql-done? cursor) -> :t | :nil
	(>= (second p) (length (first p))))

(defun sql-word? (tok word)
	; (sql-word? token word) -> :t | :nil
	;the token is the bare word, any case, or the operator
	(and tok (or (eql (first tok) :id) (eql (first tok) :op))
		(eql (to-upper (second tok)) word)))

(defun sql-near (p)
	; (sql-near cursor) -> str
	;the text of the tokens from here, to say where a fault is
	(defq toks (first p) i (second p))
	(if (>= i (length toks)) "the end"
		(join (map! (# (str (second %0))) (list toks) i (min (length toks) (+ i 6))) " ")))

(defun sql-accept (p &rest words)
	; (sql-accept cursor word ...) -> :t | :nil
	;the words next, taken if they all are
	(when (every (# (sql-word? (sql-peek p (!)) %0)) words)
		(elem-set p 1 (+ (second p) (length words)))
		:t))

(defun sql-expect (p &rest words)
	; (sql-expect cursor word ...) -> :t
	(unless (apply (const sql-accept) (cat (list p) words))
		(throw (cat "SQL expected " (join words " ") " near " (sql-near p) " !") (third p)))
	:t)

(defun sql-name (p)
	; (sql-name cursor) -> str
	;a name, bare, quoted, or a string where SQLite takes one
	(defq tok (sql-peek p))
	(unless (and tok (find (first tok) '(:id :qid :str)))
		(throw (cat "SQL expected a name near " (sql-near p) " !") (third p)))
	(sql-take p)
	(second tok))

(defun sql-skip-group (p)
	; (sql-skip-group cursor) -> (token ...)
	;the tokens of a bracketed group from the ( here to its ), taken
	(sql-expect p "(")
	(defq depth 1 out (list))
	(while (> depth 0)
		(unless (defq tok (sql-take p)) (throw "SQL ( not closed !" (third p)))
		(cond
			((sql-word? tok "(") (setq depth (inc depth)))
			((sql-word? tok ")") (setq depth (dec depth))))
		(if (> depth 0) (push out tok)))
	out)

;;;;;;;;;;;;;;
; affinities
;;;;;;;;;;;;;;

(defun sql-affinity (decl)
	; (sql-affinity declared_type) -> :integer | :text | :blob | :real | :numeric
	;as SQLite gives a column its affinity from the words of its type
	(setq decl (to-upper decl))
	(cond
		((found? decl "INT") :integer)
		((or (found? decl "CHAR") (found? decl "CLOB") (found? decl "TEXT")) :text)
		((or (found? decl "BLOB") (eql decl "")) :blob)
		((or (found? decl "REAL") (found? decl "FLOA") (found? decl "DOUB")) :real)
		(:t :numeric)))

;;;;;;;;;;;;;;;;
; CREATE TABLE
;;;;;;;;;;;;;;;;

(defun sql-literal (p)
	; (sql-literal cursor) -> value
	;a literal value: a number, signed or not, a string, a blob, NULL, TRUE,
	;FALSE
	(defq tok (sql-take p) sign 1)
	(when (or (sql-word? tok "-") (sql-word? tok "+"))
		(if (sql-word? tok "-") (setq sign -1))
		(setq tok (sql-take p)))
	(cond
		((eql (first tok) :num)
			(defq v (second tok))
			(if (< sign 0) (if (double? v) (neg v) (- 0 v)) v))
		((eql (first tok) :str) (second tok))
		((eql (first tok) :blob) (second tok))
		((sql-word? tok "NULL") :nil)
		((sql-word? tok "TRUE") 1)
		((sql-word? tok "FALSE") 0)
		(:t (throw (cat "SQL expected a literal near " (sql-near p) " !") (third p)))))

(defun sql-conflict (p)
	; (sql-conflict cursor)
	;an ON CONFLICT clause taken and let be
	(when (sql-accept p "ON" "CONFLICT") (sql-take p)))

(defun sql-name-list (p)
	; (sql-name-list cursor) -> ((name desc collate) ...)
	;a bracketed list of indexed columns, an expression's name :nil
	(sql-expect p "(")
	(defq out (list) more :t)
	(while more
		;the tokens of one, to a , or ) not in brackets
		(defq toks (list) depth 0)
		(while (and (defq tok (sql-peek p))
				(or (> depth 0) (notany (# (sql-word? tok %0)) '("," ")"))))
			(cond
				((sql-word? tok "(") (setq depth (inc depth)))
				((sql-word? tok ")") (setq depth (dec depth))))
			(push toks (sql-take p)))
		(defq desc :nil collate :nil n (length toks))
		(cond
			((and (> n 1) (sql-word? (last toks) "DESC")) (setq desc :t n (dec n)))
			((and (> n 1) (sql-word? (last toks) "ASC")) (setq n (dec n))))
		(and (> n 2) (sql-word? (elem-get toks (- n 2)) "COLLATE")
			(setq collate (to-upper (str (second (elem-get toks (dec n))))) n (- n 2)))
		(when (= n 0) (throw (cat "SQL expected a column near " (sql-near p) " !") (third p)))
		(push out (list (and (= n 1) (find (first (first toks)) '(:id :qid :str))
			(second (first toks))) desc collate))
		(setq more (sql-accept p ",")))
	(sql-expect p ")")
	out)

(defun sql-column (p)
	; (sql-column cursor) -> column
	;a column of a CREATE TABLE: its name, declared type and constraints
	(def (defq col (env 1)) :name (sql-name p) :type "" :pk :nil :desc :nil
		:notnull :nil :unique :nil :default :nil :has_default :nil :collate :nil
		:check :nil :generated :nil :autoincrement :nil)
	;the type, words then a bracket of numbers
	(defq words (list))
	(while (and (defq tok (sql-peek p)) (find (first tok) '(:id :qid))
			(notany (# (sql-word? tok %0)) '("CONSTRAINT" "PRIMARY" "NOT" "NULL" "UNIQUE"
				"CHECK" "DEFAULT" "COLLATE" "REFERENCES" "GENERATED" "AS")))
		(push words (second (sql-take p))))
	(defq decl (join words " "))
	(when (sql-word? (sql-peek p) "(")
		(setq decl (cat decl "(" (join (map (# (str (second %0))) (sql-skip-group p)) "") ")")))
	(def col :type decl)
	;the constraints
	(defq more :t)
	(while more
		(cond
			((sql-accept p "CONSTRAINT") (sql-name p))
			((sql-accept p "PRIMARY" "KEY")
				(def col :pk :t)
				(cond ((sql-accept p "DESC") (def col :desc :t)) ((sql-accept p "ASC")))
				(sql-conflict p)
				(if (sql-accept p "AUTOINCREMENT") (def col :autoincrement :t)))
			((sql-accept p "NOT" "NULL") (def col :notnull :t) (sql-conflict p))
			((sql-accept p "NULL") (sql-conflict p))
			((sql-accept p "UNIQUE") (def col :unique :t) (sql-conflict p))
			((sql-accept p "CHECK") (sql-skip-group p) (def col :check :t))
			((sql-accept p "DEFAULT")
				(def col :has_default :t)
				(if (sql-word? (sql-peek p) "(")
					(defq group (sql-skip-group p) gp (list group 0 (third p))
						v (sql-literal gp))
					(defq v (sql-literal p)))
				(def col :default v))
			((sql-accept p "COLLATE") (def col :collate (to-upper (sql-name p))))
			((sql-accept p "REFERENCES")
				(sql-name p)
				(if (sql-word? (sql-peek p) "(") (sql-skip-group p))
				(while (and (defq tok (sql-peek p))
						(notany (# (sql-word? tok %0)) '("," ")" "CONSTRAINT" "PRIMARY" "NOT"
							"NULL" "UNIQUE" "CHECK" "DEFAULT" "COLLATE" "REFERENCES" "GENERATED" "AS")))
					(if (sql-word? tok "(") (sql-skip-group p) (sql-take p))))
			((or (sql-accept p "GENERATED" "ALWAYS" "AS") (sql-accept p "AS"))
				(sql-skip-group p)
				(def col :generated :t)
				(or (sql-accept p "STORED") (sql-accept p "VIRTUAL")))
			(:t (setq more :nil))))
	col)

(defun sql-parse-table (p)
	; (sql-parse-table cursor) -> table
	;a CREATE TABLE, the cursor past its TABLE
	(def (defq tbl (env 1)) :cols (list) :ipk :nil :keys (list) :without_rowid :nil
		:check :nil :generated :nil :autoincrement :nil :if_not :nil)
	(if (sql-accept p "IF" "NOT" "EXISTS") (def tbl :if_not :t))
	(defq name (sql-name p))
	(when (sql-accept p ".") (setq name (sql-name p)))
	(def tbl :name name)
	(when (sql-accept p "AS") (throw "SQL CREATE TABLE AS not supported !" (third p)))
	(sql-expect p "(")
	(defq cols (list) keys (list) pk_cols :nil more :t)
	(while more
		(cond
			((or (sql-word? (sql-peek p) "CONSTRAINT")
					(sql-word? (sql-peek p) "PRIMARY") (sql-word? (sql-peek p) "UNIQUE")
					(sql-word? (sql-peek p) "CHECK") (sql-word? (sql-peek p) "FOREIGN"))
				(if (sql-accept p "CONSTRAINT") (sql-name p))
				(cond
					((sql-accept p "PRIMARY" "KEY")
						(setq pk_cols (sql-name-list p))
						(push keys (list :pk pk_cols))
						(sql-conflict p))
					((sql-accept p "UNIQUE")
						(push keys (list :unique (sql-name-list p)))
						(sql-conflict p))
					((sql-accept p "CHECK") (sql-skip-group p) (def tbl :check :t))
					((sql-accept p "FOREIGN" "KEY")
						(sql-skip-group p)
						(sql-expect p "REFERENCES")
						(sql-name p)
						(if (sql-word? (sql-peek p) "(") (sql-skip-group p))
						(while (and (defq tok (sql-peek p)) (notany (# (sql-word? tok %0)) '("," ")")))
							(if (sql-word? tok "(") (sql-skip-group p) (sql-take p))))))
			(:t (defq col (sql-column p))
				(push cols col)
				(if (get :check col) (def tbl :check :t))
				(if (get :generated col) (def tbl :generated :t))
				(if (get :autoincrement col) (def tbl :autoincrement :t))
				(when (get :pk col)
					(setq pk_cols (list (list (get :name col) (get :desc col) (get :collate col))))
					(push keys (list :pk pk_cols)))
				(if (get :unique col)
					(push keys (list :unique (list (list (get :name col) :nil (get :collate col))))))))
		(setq more (sql-accept p ",")))
	(sql-expect p ")")
	(while (or (sql-accept p "WITHOUT") (sql-accept p "STRICT") (sql-accept p ","))
		(when (sql-word? (sql-peek p) "ROWID")
			(sql-take p)
			(def tbl :without_rowid :t)))
	(each (# (def %0 :affinity (sql-affinity (get :type %0)))) cols)
	(def tbl :cols cols)
	;an INTEGER PRIMARY KEY of one column, not DESC, is the rowid itself
	(when (and pk_cols (= (length pk_cols) 1) (not (get :without_rowid tbl)))
		(bind '((pk_name pk_desc &ignore)) pk_cols)
		(defq i (some (# (if (eql (to-upper (get :name %0)) (to-upper pk_name)) (!))) cols))
		(when (and i (eql (to-upper (get :type (elem-get cols i))) "INTEGER")
				(nand (get :pk (elem-get cols i)) (get :desc (elem-get cols i))))
			(def tbl :ipk i)
			(setq keys (filter (# (nql (first %0) :pk)) keys))))
	;the keys an autoindex is made for, in order, one over the same columns as
	;one before it made by that one
	(def tbl :keys (reduce (lambda (out (kind key_cols))
			(defq names (map (# (to-upper (first %0))) key_cols))
			(unless (some (# (and (= (length (second %0)) (length names))
						(every (lambda (a b) (eql (to-upper (first a)) b)) (second %0) names)))
					out)
				(push out (list kind key_cols)))
			out)
		keys (list)))
	tbl)

;;;;;;;;;;;;;;;;
; CREATE INDEX
;;;;;;;;;;;;;;;;

(defun sql-parse-index (p unique)
	; (sql-parse-index cursor unique) -> index
	;a CREATE INDEX, the cursor past its INDEX
	(def (defq idx (env 1)) :unique unique :where :nil :if_not :nil)
	(if (sql-accept p "IF" "NOT" "EXISTS") (def idx :if_not :t))
	(defq name (sql-name p))
	(when (sql-accept p ".") (setq name (sql-name p)))
	(def idx :name name)
	(sql-expect p "ON")
	(def idx :table (sql-name p) :cols (sql-name-list p))
	(when (sql-accept p "WHERE")
		(def idx :where :t)
		(while (sql-take p)))
	idx)

(defun sql-schema-sql (text)
	; (sql-schema-sql str) -> (:table table) | (:index index) | (:other :nil)
	;what a CREATE of the schema makes
	(defq p (sql-cursor text))
	(sql-expect p "CREATE")
	(or (sql-accept p "TEMP") (sql-accept p "TEMPORARY"))
	(cond
		((sql-accept p "TABLE") (list :table (sql-parse-table p)))
		((sql-accept p "UNIQUE" "INDEX") (list :index (sql-parse-index p :t)))
		((sql-accept p "INDEX") (list :index (sql-parse-index p :nil)))
		((list :other :nil))))

(export-symbols '(sql-tokens sql-cursor sql-peek sql-take sql-done? sql-word?
	sql-near sql-accept sql-expect sql-name sql-skip-group sql-affinity
	sql-literal sql-name-list sql-parse-table sql-parse-index sql-schema-sql))
(env-pop)
