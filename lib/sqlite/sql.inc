;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; SQL statements
;
; SQL text run on a database by the calls of sqlite.inc and nothing of its
; own, so the two can never disagree. A subset, documented, and anything
; outside it refused, naming the part not known: never a wrong answer.
;
;	CREATE TABLE, CREATE [UNIQUE] INDEX, DROP TABLE, DROP INDEX
;	INSERT INTO t [(cols)] VALUES (...), ... | DEFAULT VALUES
;	SELECT [DISTINCT] cols | * [FROM t] [WHERE e] [ORDER BY e [ASC|DESC], ...]
;		[LIMIT n [OFFSET m]]
;	UPDATE t SET col = e, ... [WHERE e]
;	DELETE FROM t [WHERE e]
;	BEGIN, COMMIT, END, ROLLBACK
;
; An expression is of literals, ? parameters, columns, the operators of
; SQLite, IS [NOT], [NOT] IN (...), [NOT] BETWEEN, [NOT] LIKE, ISNULL,
; NOTNULL, and the functions LENGTH LOWER UPPER ABS COALESCE IFNULL NULLIF
; TYPEOF SUBSTR, and in a SELECT's columns the aggregates COUNT SUM TOTAL
; AVG MIN MAX over all the rows. It is made a list of steps, postfix, by
; the operators' precedence, and run on a stack, no recursion.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./sqlite.inc")
(import "././consts/numbers.inc")

;module
(env-push)

(defq +sql_clauses ''("FROM" "WHERE" "ORDER" "LIMIT" "OFFSET" "GROUP" "HAVING" "UNION"
		"EXCEPT" "INTERSECT" "ASC" "DESC")
	+sql_precs (Fmap 31) +sql_compares (Fset 11) +sql_aggregates (Fset 11))

;how tight the operators hold what is either side of them, the loosest
;first, those of a row alike
(enums +sql_prec 1
	(enum or and not equal less add times join neg))
(each (lambda (names prec) (each (# (. +sql_precs :insert %0 prec)) names))
	'(("OR") ("AND") ("NOT")
	("=" "!=" "IS" "ISNOT" "IN" "NOTIN" "LIKE" "NOTLIKE" "BETWEEN" "NOTBETWEEN")
	("<" "<=" ">" ">=") ("+" "-") ("*" "/" "%") ("||") ("NEG"))
	(list +sql_prec_or +sql_prec_and +sql_prec_not +sql_prec_equal +sql_prec_less
		+sql_prec_add +sql_prec_times +sql_prec_join +sql_prec_neg))

;an operator waiting on the stack of (sql-expr): :opr, its name, how tight
;it holds, how many it takes, and is it a BETWEEN waiting for its AND
(enums +sql_opr 0
	(enum kind name prec args between))

;a column of a SELECT, (sql-select-items): :star, :expr or :agg, which
;aggregate, the steps that work it out, and its name
(enums +sql_item 0
	(enum kind aggregate steps name))

(each (# (. +sql_compares :insert %0)) '("=" "!=" "<" "<=" ">" ">=" "IS" "ISNOT"))
(each (# (. +sql_aggregates :insert %0)) '("COUNT" "SUM" "TOTAL" "AVG" "MIN" "MAX"))

;;;;;;;;;;;;
; values
;;;;;;;;;;;;

(defun sql-text (v)
	; (sql-text value) -> str
	;a value as text, as || and LIKE take it
	(cond
		((bytes? v) (sqlite-bytes-str v))
		((double? v) (sqlite-affinity :text v))
		((num? v) (str v))
		(:t v)))

(defun sql-number (v)
	; (sql-number value) -> num | double
	;a value as a number, as the sums take it, text not one 0
	(if (bytes? v) (setq v (sqlite-bytes-str v)))
	(cond
		((num? v) v)
		((sqlite-text-number v))
		(0)))

(defun sql-truth (v)
	; (sql-truth value) -> 1 | 0 | :nil
	(cond
		((nil? v) :nil)
		((= (sql-number v) 0) 0)
		(1)))

(defun sql-like (s pat)
	; (sql-like str pattern) -> :t | :nil
	;the pattern matches all of the text, % any run, _ any one, letters of
	;any case: one pass, going back to just after the last % on a miss
	(defq s (to-upper s) pat (to-upper pat) i 0 j 0 n (length s) m (length pat)
		star -1 back 0 going :t)
	(while (and going (< i n))
		(cond
			((and (< j m) (eql (elem-get pat j) "%"))
				(setq star j back i j (inc j)))
			((and (< j m) (or (eql (elem-get pat j) "_") (eql (elem-get pat j) (elem-get s i))))
				(setq i (inc i) j (inc j)))
			((>= star 0)
				(setq back (inc back) i back j (inc star)))
			((setq going :nil))))
	(while (and going (< j m) (eql (elem-get pat j) "%")) (setq j (inc j)))
	(and going (= j m)))

(defun sql-args (stack n)
	; (sql-args stack n) -> (value ...)
	;the top n of the stack, first pushed first, taken off it
	(defq args (slice stack (- (length stack) n) (length stack)))
	(times n (pop stack))
	args)

(defun sql-sum (name a b)
	; (sql-sum name value value) -> value
	(cond
		((or (nil? a) (nil? b)) :nil)
		((eql name "||") (cat (sql-text a) (sql-text b)))
		(:t (setq a (sql-number a) b (sql-number b))
			(cond
				((and (num?? a) (num?? b))
					(case name
						("+" (+ a b)) ("-" (- a b)) ("*" (* a b))
						("/" (if (= b 0) :nil (/ a b)))
						(:t (if (= b 0) :nil (% a b)))))
				((eql name "%")
					(if (= (n2i b) 0) :nil (n2d (% (n2i a) (n2i b)))))
				(:t (setq a (n2d a) b (n2d b))
					(case name
						("+" (+ a b)) ("-" (- a b)) ("*" (* a b))
						(:t (if (= b +double_0) :nil (/ a b)))))))))

(defun sql-op (stack name n)
	; (sql-op stack name n)
	;the operator applied to the top n of the stack, its value pushed
	(defq args (sql-args stack n))
	(bind '(a &optional b c) args)
	(push stack (cond
		((eql name "AND")
			(cond ((or (eql (sql-truth a) 0) (eql (sql-truth b) 0)) 0)
				((or (nil? a) (nil? b)) :nil) (1)))
		((eql name "OR")
			(cond ((or (eql (sql-truth a) 1) (eql (sql-truth b) 1)) 1)
				((or (nil? a) (nil? b)) :nil) (0)))
		((eql name "NOT") (if (nil? a) :nil (- 1 (sql-truth a))))
		((eql name "NEG")
			(cond ((nil? a) :nil) ((double? (setq a (sql-number a))) (neg a)) ((- 0 a))))
		((eql name "IS") (if (= (sqlite-compare a b) 0) 1 0))
		((eql name "ISNOT") (if (= (sqlite-compare a b) 0) 0 1))
		((eql name "ISNULL") (if (nil? a) 1 0))
		((eql name "NOTNULL") (if (nil? a) 0 1))
		((or (eql name "IN") (eql name "NOTIN"))
			(defq found (cond
				((nil? a) :nil)
				((some! (# (and %0 (= (sqlite-compare a %0) 0) 1)) (list args) :nil 1 n))
				((some! (const nil?) (list args) :nil 1 n) :nil)
				(0)))
			(if (and found (eql name "NOTIN")) (- 1 found) found))
		((or (eql name "BETWEEN") (eql name "NOTBETWEEN"))
			(defq lo (cond ((or (nil? a) (nil? b)) :nil) ((>= (sqlite-compare a b) 0) 1) (0))
				hi (cond ((or (nil? a) (nil? c)) :nil) ((<= (sqlite-compare a c) 0) 1) (0))
				in (cond ((or (eql lo 0) (eql hi 0)) 0) ((or (nil? lo) (nil? hi)) :nil) (1)))
			(if (and in (eql name "NOTBETWEEN")) (- 1 in) in))
		((or (eql name "LIKE") (eql name "NOTLIKE"))
			(cond ((or (nil? a) (nil? b)) :nil)
				((eql (sql-like (sql-text a) (sql-text b)) (eql name "LIKE")) 1)
				(0)))
		((. +sql_compares :find name)
			(cond
				((or (nil? a) (nil? b)) :nil)
				((defq c (sqlite-compare a b))
					(if (case name
							("=" (= c 0)) ("!=" (/= c 0)) ("<" (< c 0))
							("<=" (<= c 0)) (">" (> c 0)) (:t (>= c 0)))
						1 0))))
		((sql-sum name a b)))))

(defun sql-utf8-length (s)
	; (sql-utf8-length str) -> characters
	(reduce (# (if (= (logand (code %1) 0xc0) 0x80) %0 (inc %0))) s 0))

(defun sql-fn (stack name n)
	; (sql-fn stack name n)
	;the function applied to the top n of the stack, its value pushed
	(defq args (sql-args stack n))
	(bind '(&optional a b c) args)
	(push stack (cond
		((eql name "COALESCE") (some (# %0) args))
		((eql name "IFNULL") (if (nil? a) b a))
		((eql name "NULLIF") (if (and a b (= (sqlite-compare a b) 0)) :nil a))
		((/= n (if (eql name "SUBSTR") n 1))
			(throw (str "SQL " name " of " n " arguments not supported !") name))
		((eql name "TYPEOF")
			(cond ((nil? a) "null") ((bytes? a) "blob") ((double? a) "real") ((num? a) "integer") ("text")))
		((nil? a) :nil)
		((eql name "LENGTH") (if (bytes? a) (length a) (sql-utf8-length (sql-text a))))
		((eql name "UPPER") (to-upper (sql-text a)))
		((eql name "LOWER") (to-lower (sql-text a)))
		((eql name "ABS") (abs (sql-number a)))
		((eql name "SUBSTR")
			(defq s (sql-text a) len (length s) from (dec (sql-number b))
				from (if (< from 0) (max 0 (+ len from 1)) from)
				to (if c (+ from (sql-number c)) len))
			(slice s (min from len) (max (min from len) (min to len))))
		((throw (cat "SQL function " name " not supported !") name)))))

(defun sql-eval (rpn rowid row params)
	; (sql-eval steps rowid row params) -> value
	(defq stack (list))
	(each (lambda ((kind a b))
			(case kind
				(:lit (push stack a))
				(:param
					(unless (< a (length params)) (throw "SQL parameter not given !" a))
					(push stack (elem-get params a)))
				(:col (push stack (cond
					((>= a 0) (elem-get row a))
					(rowid)
					((throw "SQL rowid not known here !" :nil)))))
				(:aff (push stack (sqlite-affinity a (pop stack))))
				(:op (sql-op stack a b))
				(:fn (sql-fn stack a b))))
		rpn)
	(pop stack))

;;;;;;;;;;;;;;;;;;;;;
; making expressions
;;;;;;;;;;;;;;;;;;;;;

(defun sql-column-step (p info)
	; (sql-column-step cursor table_info) -> (:col idx)
	;a column named, maybe of its table, t.col
	(defq name (sql-name p))
	(when (sql-accept p ".") (setq name (sql-name p)))
	(unless info (throw (cat "SQL no table for the column " name " !") (third p)))
	(defq at (sqlite-col-index info name))
	(unless at (throw (cat "SQL no such column: " name " !") (third p)))
	(list :col (if (and (= at -1) (get :ipk info)) (get :ipk info) at) :nil))

(defun sql-affinity-of (info step)
	; (sql-affinity-of table_info step) -> :nil | affinity
	(and info (eql (first step) :col)
		(if (= (second step) -1) :integer
			(get :affinity (elem-get (get :cols info) (second step))))))

(defun sql-emit (out op info)
	; (sql-emit out op table_info)
	;an operator put out, a comparison of a column and a value given the
	;column's affinity, as SQLite compares them
	(bind '(& name & n &ignore) op)
	(when (and (= n 2) (. +sql_compares :find name) (>= (length out) 2))
		(defq a (elem-get out -3) b (last out))
		(cond
			((and (defq aff (sql-affinity-of info a)) (find (first b) '(:lit :param)))
				(push out (list :aff aff :nil)))
			((and (defq aff (sql-affinity-of info b)) (find (first a) '(:lit :param)))
				(pop out)
				(push out (list :aff aff :nil) b))))
	(push out (list :op name n)))

(defun sql-pop-ops (out ops info prec)
	; (sql-pop-ops out ops table_info prec)
	;the operators of the stack of this precedence or more put out, as far as
	;a bracket or a BETWEEN waiting for its AND
	(while (and (nempty? ops) (eql (first (defq top (last ops))) :opr)
			(not (elem-get top +sql_opr_between)) (>= (third top) prec))
		(sql-emit out (pop ops) info)))

(defun sql-op-name (p)
	; (sql-op-name cursor) -> :nil | name
	;the operator next, taken, its name as the steps have it
	(defq tok (sql-peek p) word (if tok (to-upper (str (second tok))) ""))
	(cond
		((not tok) :nil)
		((eql (first tok) :op)
			(cond
				((find word '("=" "==")) (sql-take p) "=")
				((find word '("!=" "<>")) (sql-take p) "!=")
				((find word '("<" "<=" ">" ">=" "+" "-" "*" "/" "%" "||")) (sql-take p) word)))
		((nql (first tok) :id) :nil)
		((find word '("AND" "OR" "IN" "LIKE" "BETWEEN" "ISNULL" "NOTNULL")) (sql-take p) word)
		((eql word "IS")
			(sql-take p)
			(if (sql-accept p "NOT") "ISNOT" "IS"))
		((and (eql word "NOT") (defq next (sql-peek p 1))
				(find (to-upper (str (second next))) '("IN" "LIKE" "BETWEEN")))
			(sql-take p)
			(cat "NOT" (to-upper (second (sql-take p)))))))

(defun sql-expr (p info)
	; (sql-expr cursor table_info) -> steps
	;an expression read, to the first word that can not go on with it, as the
	;steps that work it out, postfix
	(defq out (list) ops (list) operand :t depth 0 going :t)
	(while going
		(defq tok (sql-peek p))
		(cond
			(operand
				(unless tok (throw "SQL expression not ended !" (third p)))
				(setq operand :nil)
				(cond
					((find (first tok) '(:num :str :blob)) (sql-take p) (push out (list :lit (second tok) :nil)))
					((eql (first tok) :param) (sql-take p) (push out (list :param (second tok) :nil)))
					((sql-accept p "NULL") (push out (list :lit :nil :nil)))
					((sql-accept p "TRUE") (push out (list :lit 1 :nil)))
					((sql-accept p "FALSE") (push out (list :lit 0 :nil)))
					((sql-accept p "-") (push ops (list :opr "NEG" +sql_prec_neg 1 :nil)) (setq operand :t))
					((sql-accept p "+") (setq operand :t))
					((sql-accept p "NOT") (push ops (list :opr "NOT" +sql_prec_not 1 :nil)) (setq operand :t))
					((sql-accept p "(")
						(push ops (list :paren 0))
						(setq depth (inc depth) operand :t))
					((and (find (first tok) '(:id :qid)) (sql-word? (sql-peek p 1) "("))
						(defq name (to-upper (second (sql-take p))))
						(sql-take p)
						(cond
							((. +sql_aggregates :find name)
								(throw (cat "SQL " name " not supported inside an expression !") (third p)))
							((sql-accept p ")") (push out (list :fn name 0)))
							(:t (push ops (list :call name) (list :paren 0))
								(setq depth (inc depth) operand :t))))
					((find (first tok) '(:id :qid)) (push out (sql-column-step p info)))
					((throw (cat "SQL expected a value near " (sql-near p) " !") (third p)))))
			((and tok (sql-word? tok ","))
				(when (= depth 0) (setq going :nil))
				(when going
					(sql-take p)
					(until (eql (first (last ops)) :paren) (sql-emit out (pop ops) info))
					(elem-set (last ops) 1 (inc (second (last ops))))
					(setq operand :t)))
			((and tok (sql-word? tok ")"))
				(when (= depth 0) (setq going :nil))
				(when going
					(sql-take p)
					(until (eql (first (last ops)) :paren) (sql-emit out (pop ops) info))
					(defq count (inc (second (pop ops))))
					(setq depth (dec depth))
					(when (eql (first (last ops)) :call)
						(defq call (pop ops))
						(if (find (second call) '("IN" "NOTIN"))
							(sql-emit out (list :opr (second call) +sql_prec_equal (inc count) :nil) info)
							(push out (list :fn (second call) count))))))
			((defq name (sql-op-name p))
				(setq operand :t)
				(cond
					((find name '("ISNULL" "NOTNULL"))
						(sql-pop-ops out ops info +sql_prec_equal)
						(push out (list :op name 1))
						(setq operand :nil))
					((find name '("IN" "NOTIN"))
						(sql-pop-ops out ops info +sql_prec_equal)
						(sql-expect p "(")
						(cond
							((sql-accept p ")") (sql-emit out (list :opr name +sql_prec_equal 1 :nil) info) (setq operand :nil))
							(:t (push ops (list :call name) (list :paren 0))
								(setq depth (inc depth)))))
					((find name '("BETWEEN" "NOTBETWEEN"))
						(sql-pop-ops out ops info +sql_prec_equal)
						(push ops (list :opr name +sql_prec_equal 3 :t)))
					((eql name "AND")
						(sql-pop-ops out ops info +sql_prec_and)
						(if (and (nempty? ops) (eql (first (last ops)) :opr) (elem-get (last ops) +sql_opr_between))
							(elem-set (last ops) +sql_opr_between :nil)
							(push ops (list :opr "AND" +sql_prec_and 2 :nil))))
					(:t (defq prec (. +sql_precs :find name))
						(sql-pop-ops out ops info prec)
						(push ops (list :opr name prec 2 :nil)))))
			((setq going :nil))))
	(if (> depth 0) (throw "SQL ( not closed !" (third p)))
	(while (nempty? ops)
		(defq op (pop ops))
		(unless (eql (first op) :opr) (throw "SQL ( not closed !" (third p)))
		(if (elem-get op +sql_opr_between) (throw "SQL BETWEEN with no AND !" (third p)))
		(sql-emit out op info))
	out)

;;;;;;;;;;;;;
; statements
;;;;;;;;;;;;;

(defun sql-statement-text (p)
	; (sql-statement-text cursor) -> str
	;the text of the statement from here to its ; or the end, taken
	(defq toks (first p) i (second p) start (third (elem-get toks i)) end start)
	(while (and (defq tok (sql-peek p)) (not (sql-word? tok ";")))
		(setq end (elem-get (sql-take p) 3)))
	(slice (third p) start end))

(defun sql-table-info (db name)
	; (sql-table-info db name) -> table_info
	(get :info (sqlite-table-entry db name)))

(defun sql-rowid-set (db table where params)
	; (sql-rowid-set db table steps params) -> :nil | fset
	;the rowids of the rows the where is true of, :nil with no where
	(when where
		(defq entry (sqlite-table-entry db table) info (get :info entry) set (Fset 101))
		(each (lambda ((rowid vals))
				(if (eql (sql-truth (sql-eval where rowid (sqlite-user-row info rowid vals) params)) 1)
					(. set :insert rowid)))
			(get :rows entry))
		set))

(defun sql-insert-stmt (db p params)
	; (sql-insert-stmt db cursor params) -> rowid
	(if (sql-word? (sql-peek p) "OR") (throw "SQL INSERT OR not supported !" (third p)))
	(sql-expect p "INTO")
	(defq table (sql-name p) cols :nil rows (list) rowid :nil)
	(when (sql-accept p "(")
		(setq cols (list))
		(push cols (sql-name p))
		(while (sql-accept p ",") (push cols (sql-name p)))
		(sql-expect p ")"))
	(cond
		((sql-accept p "DEFAULT" "VALUES") (push rows (list)))
		((sql-accept p "VALUES")
			(defq more :t)
			(while more
				(sql-expect p "(")
				(defq vals (list (sql-eval (sql-expr p :nil) :nil (list) params)))
				(while (sql-accept p ",") (push vals (sql-eval (sql-expr p :nil) :nil (list) params)))
				(sql-expect p ")")
				(when cols
					(unless (= (length cols) (length vals))
						(throw (str "SQL " (length cols) " columns and " (length vals) " values !") (third p)))
					(setq vals (map (const list) cols vals)))
				(push rows vals)
				(setq more (sql-accept p ","))))
		((throw (cat "SQL INSERT of that not supported near " (sql-near p) " !") (third p))))
	(sql-tx db (lambda () (each (# (setq rowid (sql-insert db table %0))) rows)))
	rowid)

(defun sql-update-stmt (db p params)
	; (sql-update-stmt db cursor params) -> n
	(if (sql-word? (sql-peek p) "OR") (throw "SQL UPDATE OR not supported !" (third p)))
	(defq table (sql-name p) info (sql-table-info db table) sets (list) where :nil)
	(sql-expect p "SET")
	(defq more :t)
	(while more
		(defq col (sql-name p))
		(sql-expect p "=")
		(push sets (list col `(lambda (row) (,(const sql-eval) ',(sql-expr p info) :nil row ',params))))
		(setq more (sql-accept p ",")))
	(if (sql-accept p "WHERE") (setq where (sql-expr p info)))
	(if where
		(sql-update db table sets :rowids (sql-rowid-set db table where params))
		(sql-update db table sets)))

(defun sql-delete-stmt (db p params)
	; (sql-delete-stmt db cursor params) -> n
	(sql-expect p "FROM")
	(defq table (sql-name p) info (sql-table-info db table) where :nil)
	(if (sql-accept p "WHERE") (setq where (sql-expr p info)))
	(if where
		(sql-delete db table :rowids (sql-rowid-set db table where params))
		(sql-delete db table)))

(defun sql-from (p)
	; (sql-from cursor) -> :nil | table
	;the table the SELECT is of, found ahead, the cursor left where it was
	(defq toks (first p) i (second p) depth 0 table :nil)
	(while (and (< i (length toks)) (not table) (>= depth 0)
			(nand (= depth 0) (sql-word? (elem-get toks i) ";")))
		(defq tok (elem-get toks i))
		(cond
			((sql-word? tok "(") (setq depth (inc depth)))
			((sql-word? tok ")") (setq depth (dec depth)))
			((and (= depth 0) (sql-word? tok "FROM") (< (inc i) (length toks)))
				(setq table (second (elem-get toks (inc i))))))
		(setq i (inc i)))
	table)

(defun sql-select-items (p info)
	; (sql-select-items cursor table_info) -> ((kind aggregate steps name) ...)
	;the columns of a SELECT, each a +sql_item: (:star), (:expr :nil steps
	;name), (:agg aggregate steps name)
	(defq items (list) more :t)
	(while more
		(defq tok (sql-peek p) start (third tok))
		(cond
			((sql-accept p "*")
				(unless info (throw "SQL * with no table !" (third p)))
				(push items (list :star :nil :nil :nil)))
			((and tok (find (first tok) '(:id :qid)) (sql-word? (sql-peek p 1) "(")
					(. +sql_aggregates :find (to-upper (str (second tok)))))
				(defq name (to-upper (second (sql-take p))))
				(sql-take p)
				(defq steps (if (and (eql name "COUNT") (sql-accept p "*")) :star (sql-expr p info)))
				(sql-expect p ")")
				(unless (or (sql-done? p) (find (to-upper (str (second (sql-peek p)))) '("," "FROM" "AS" ";")))
					(throw (cat "SQL " name " not supported inside an expression !") (third p)))
				(push items (list :agg name steps :nil)))
			(:t (push items (list :expr :nil (sql-expr p info) :nil))))
		;its name, as written or as said by AS
		(defq end (if (sql-done? p) (length (third p)) (third (sql-peek p))))
		(cond
			((eql (first (last items)) :star))
			((sql-accept p "AS") (elem-set (last items) +sql_item_name (sql-name p)))
			((and (defq tok (sql-peek p)) (or (eql (first tok) :qid)
					(and (eql (first tok) :id) (not (find (to-upper (second tok)) +sql_clauses)))))
				(elem-set (last items) +sql_item_name (sql-name p)))
			((elem-set (last items) +sql_item_name (trim (slice (third p) start end)))))
		(setq more (sql-accept p ",")))
	items)

(defun sql-aggregate (name steps rows params)
	; (sql-aggregate name steps ((rowid row) ...) params) -> value
	(if (eql steps :star) (length rows)
		(defq vals (filter (# (not (nil? %0)))
			(map (lambda ((rowid row)) (sql-eval steps rowid row params)) rows)))
		(cond
			((eql name "COUNT") (length vals))
			((eql name "TOTAL") (reduce (# (+ %0 (n2d (sql-number %1)))) vals +double_0))
			((empty? vals) :nil)
			((eql name "SUM")
				(defq nums (map (const sql-number) vals))
				(if (every (const num??) nums) (reduce (const +) nums 0)
					(reduce (# (+ %0 (n2d %1))) nums +double_0)))
			((eql name "AVG")
				(/ (reduce (# (+ %0 (n2d (sql-number %1)))) vals +double_0) (n2d (length vals))))
			((eql name "MIN") (reduce (# (if (< (sqlite-compare %1 %0) 0) %1 %0)) vals))
			(:t (reduce (# (if (> (sqlite-compare %1 %0) 0) %1 %0)) vals)))))

(defun sql-select-stmt (db p params)
	; (sql-select-stmt db cursor params) -> (row ...)
	(defq table (sql-from p) info (if table (sql-table-info db table))
		distinct (sql-accept p "DISTINCT") items (progn (sql-accept p "ALL") (sql-select-items p info))
		where :nil order (list) limit :nil offset 0)
	(when (sql-accept p "FROM")
		(sql-name p)
		(cond
			((sql-accept p "AS") (sql-name p))
			((and (defq tok (sql-peek p)) (eql (first tok) :id)
					(not (find (to-upper (second tok)) +sql_clauses))
					(notany (# (sql-word? tok %0)) '("JOIN" "INNER" "LEFT" "CROSS" "NATURAL")))
				(sql-take p)))
		(when (sql-word? (sql-peek p) ",") (throw "SQL a SELECT of two tables not supported !" (third p)))
		(when (some (# (sql-word? (sql-peek p) %0)) '("JOIN" "INNER" "LEFT" "CROSS" "NATURAL"))
			(throw "SQL JOIN not supported !" (third p))))
	(if (sql-accept p "WHERE") (setq where (sql-expr p info)))
	(if (some (# (sql-word? (sql-peek p) %0)) '("GROUP" "HAVING" "UNION" "EXCEPT" "INTERSECT"))
		(throw (cat "SQL " (to-upper (second (sql-peek p))) " not supported !") (third p)))
	(when (sql-accept p "ORDER" "BY")
		(defq more :t)
		(while more
			;a number alone is a column of the result, a name alone one's name as
			;given there if no column of the table has it, else an expression
			(defq tok (sql-peek p) next (sql-peek p 1) at :nil
				alone (or (not next) (some (# (sql-word? next %0)) '("," "ASC" "DESC" "LIMIT" ";"))))
			(cond
				((and alone (eql (first tok) :num)) (setq at (dec (second tok))))
				((and alone (find (first tok) '(:id :qid))
						(nand info (sqlite-col-index info (second tok))))
					(setq at (some (# (and (elem-get %0 +sql_item_name) (sqlite-name= (elem-get %0 +sql_item_name) (second tok)) (!)))
						items))))
			(and at (not (< -1 at (length items)))
				(throw "SQL ORDER BY of a column not there !" (third p)))
			(defq key (if at (progn (sql-take p) (list :out at)) (list :expr (sql-expr p info))))
			(push order (list key (cond ((sql-accept p "DESC") :t) ((sql-accept p "ASC") :nil))))
			(setq more (sql-accept p ","))))
	(when (sql-accept p "LIMIT")
		(setq limit (sql-number (sql-eval (sql-expr p :nil) :nil (list) params)))
		(cond
			((sql-accept p "OFFSET") (setq offset (sql-number (sql-eval (sql-expr p :nil) :nil (list) params))))
			((sql-accept p ",")
				(setq offset limit limit (sql-number (sql-eval (sql-expr p :nil) :nil (list) params))))))
	;the rows the where keeps
	(defq rows (if table
			(reduce (lambda (out (rowid vals))
					(defq row (sqlite-user-row info rowid vals))
					(if (or (not where) (eql (sql-truth (sql-eval where rowid row params)) 1))
						(push out (list rowid row)) out))
				(get :rows (sqlite-table-entry db table)) (list))
			(list (list :nil (list)))))
	(cond
		((some (# (eql (first %0) :agg)) items)
			;the aggregates of all of them, one row
			(defq last_row (if (nempty? rows) (last rows) (list :nil :nil)))
			(list (reduce (lambda (out (kind name steps &ignore))
					(case kind
						(:agg (push out (sql-aggregate name steps rows params)))
						(:star (cat out (if (second last_row) (second last_row) (map (lambda (&ignore) :nil) (get :cols info)))))
						(:t (push out (if (second last_row) (sql-eval steps (first last_row) (second last_row) params))))))
				items (list))))
		(:t (defq out (map (lambda ((rowid row))
					(defq result (reduce (lambda (out (kind name steps &ignore))
							(if (eql kind :star) (cat out row) (push out (sql-eval steps rowid row params))))
						items (list)))
					(list (map (lambda ((key desc))
							(if (eql (first key) :out) (elem-get result (second key))
								(sql-eval (second key) rowid row params)))
						order) result))
				rows))
			(when distinct
				(defq seen (Fset 101))
				(setq out (filter (lambda ((keys result))
						(unless (. seen :find (defq k (sqlite-record-str result)))
							(. seen :insert k)
							:t))
					out)))
			(when (nempty? order)
				(defq descs (map (const second) order))
				(setq out (sort out (lambda ((ka &ignore) (kb &ignore))
					(sqlite-compare-list ka kb descs)))))
			(setq offset (max 0 offset) out (slice out (min offset (length out))
				(if (and limit (>= limit 0)) (min (length out) (+ offset limit)) (length out))))
			(map (const second) out))))

(defun sql-statement (db p params)
	; (sql-statement db cursor params) -> result
	;one statement run, the cursor past it
	(defq tok (sql-peek p) word (to-upper (str (second tok))))
	(cond
		((sql-accept p "SELECT") (sql-select-stmt db p params))
		((sql-accept p "INSERT") (sql-insert-stmt db p params))
		((sql-accept p "UPDATE") (sql-update-stmt db p params))
		((sql-accept p "DELETE") (sql-delete-stmt db p params))
		((sql-word? tok "CREATE")
			(defq text (sql-statement-text p) kind (first (sql-schema-sql text)))
			(case kind
				(:table (sqlite-exec-create-table db text))
				(:index (sqlite-exec-create-index db text))
				(:t (throw "SQL CREATE of that not supported !" text))))
		((sql-accept p "DROP")
			(defq kind (cond ((sql-accept p "TABLE") :table) ((sql-accept p "INDEX") :index)
					((throw "SQL DROP of that not supported !" (third p))))
				if_exists (sql-accept p "IF" "EXISTS") name (sql-name p))
			(cond
				((and if_exists (not (some (# (sqlite-name= (second (second %0)) name)) (get :schema db)))) :t)
				((eql kind :table) (sql-drop-table db name))
				((sql-drop-index db name))))
		((sql-accept p "BEGIN")
			(or (sql-accept p "DEFERRED") (sql-accept p "IMMEDIATE") (sql-accept p "EXCLUSIVE"))
			(sql-accept p "TRANSACTION")
			(sql-begin db) :t)
		((or (sql-accept p "COMMIT") (sql-accept p "END"))
			(sql-accept p "TRANSACTION")
			(sql-commit db) :t)
		((sql-accept p "ROLLBACK")
			(sql-accept p "TRANSACTION")
			(sql-rollback db) :t)
		((throw (cat "SQL " word " not supported !") (third p)))))

(defun sql-exec (db text &optional params)
	; (sql-exec db text [params]) -> result
	;the statements of the text run in turn, ? the params in order, what the
	;last gave: a SELECT its rows, an INSERT the last rowid, an UPDATE or a
	;DELETE how many rows, the rest :t
	(defq p (sql-cursor text) result :nil params (ifn params (list)))
	(until (sql-done? p)
		(unless (sql-accept p ";")
			(setq result (sql-statement db p params))
			(unless (or (sql-done? p) (sql-accept p ";"))
				(throw (cat "SQL not understood near " (sql-near p) " !") text))))
	result)

(defun sql-query (db text &optional params)
	; (sql-query db text [params]) -> (row ...)
	;the rows of a SELECT
	(defq p (sql-cursor text))
	(unless (sql-word? (sql-peek p) "SELECT") (throw "(sql-query db text) not a SELECT !" text))
	(sql-exec db text params))

(export-symbols '(sql-exec sql-query sql-expr sql-eval sql-like))
(env-pop)
