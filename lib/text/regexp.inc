;;;;;;;;;;;;;;;;;;;;;
; regexp search class
;;;;;;;;;;;;;;;;;;;;;

(import "./search.inc")
(import "./regexp_ops.inc")

;module
(env-push)

(defq +bracket_chars "()" +assert_chars "^$!" +op_cat "'" +op_tac "`"
	+op_chars "+*?|" +op_presidence "+*?'|`()")
(defmacro is-bracket-char? (%0) (static-qq (find ,%0 +bracket_chars)))
(defmacro is-assert-char? (%0) (static-qq (find ,%0 +assert_chars)))
(defmacro is-esc-char? (%0) (static-qq (eql ,%0 "\\")))
(defmacro is-op-char? (%0) (static-qq (find ,%0 +op_chars)))

(defun output (op token) (push out_types op) (push out_tokens token))
(defun concat? (&optional o) (if concat (output :op (ifn o concat))))

(defun cache (elem) ;graph element cache
	(memoize (str elem) elem 11))

(defun tokenize (line)
	(defq state :space concat :nil token :nil
		out_types (list) out_tokens (list)
		i 0 l (length line))
	(while (< i l)
		(defq c (elem-get line i))
		(case state
			(:space
				(cond
					((is-esc-char? c)
						(concat?)
						(setq state :esc))
					((defq _ (is-op-char? c))
						(if (and (find c "+*?") (< (inc i) l) (eql (elem-get line (inc i)) "?"))
							(progn
								(output :op (cat c "?"))
								(++ i))
							(output :op c))
						(setq concat (elem-get (static-q (+op_cat +op_cat +op_cat :nil)) _)))
					((defq _ (is-bracket-char? c))
						(concat? (elem-get (list concat +op_tac) _))
						(output (elem-get '(:lrb :rrb) _) c)
						(setq concat (elem-get (static-q (+op_tac +op_cat)) _)))
					((is-assert-char? c)
						(concat?)
						(output :assert c)
						(setq concat +op_cat))
					((eql c "[")
						(concat?)
						(setq token (list) state :class))
					((eql c ".")
						(concat?)
						(output :wild c)
						(setq concat +op_cat))
					(:t (concat?)
						(output :lit c)
						(setq concat +op_cat))))
			(:class
				(cond
					((eql c "]")
						(output :class (apply (const cat) token))
						(setq concat +op_cat state :space))
					(:t (push token c))))
			(:esc
				(case c
					(:t (output :lit c))
					("q" (output :lit "\q"))
					("r" (output :lit "\r"))
					("f" (output :lit "\f"))
					("v" (output :lit "\v"))
					("n" (output :lit "\n"))
					("t" (output :lit "\t"))
					("s" (output :class " \t"))
					("S" (output :class "^ \r\f\v\n\t"))
					("d" (output :class "0-9"))
					("D" (output :class "^0-9"))
					("l" (output :class "a-z"))
					("u" (output :class "A-Z"))
					("a" (output :class "A-Za-z"))
					("p" (output :class "A-Za-z0-9"))
					("w" (output :class "A-Za-z0-9_"))
					("W" (output :class "^A-Za-z0-9_"))
					("x" (output :class "A-Fa-f0-9")))
				(setq concat +op_cat state :space)))
		(++ i))
	(unless (eql state :space) (throw "Regexp bad state !" state))
	(list out_tokens out_types))

(defun postfix (tokenize_output)
	(defq stack (list) parens (list)
		out_tokens (list) out_types (list) label -2)
	(each! (lambda (token type)
			(case type
				(:lrb
					(push stack token)
					(push parens (++ label 2))
					(output :lrb label))
				(:rrb
					(unless (setq type (pop parens)) (throw "Regexp bad parens !" parens))
					(output :rrb (inc type))
					(until (eql "(" (setq token (pop stack)))
						(output :op token)))
				(:op ;precedence
					(defq p (find (first token) +op_presidence) x :t)
					(while (and x (/= 0 (length stack)))
						(defq ps (find (first (last stack)) +op_presidence))
						(cond
							((>= p ps) (output :op (pop stack)))
							(:t (setq x :nil))))
					(push stack token))
				(:t ;:lit :wild :class :assert
					(output type token)))) tokenize_output)
	(while (defq token (pop stack)) (output :op token))
	(if (nempty? parens) (throw "Regexp bad parens !" parens))
	(list out_tokens out_types))

(defun compile (postfix_output)
	;the graph, a list of elements, each its kind then what it takes: a test
	;its class, a split the offsets of its ways on, a group's edge its slot
	(defq stack (list))
	(each! (lambda (token type)
			(push stack (case type
					(:lit (cache (static-qq ((,+rx_in ,token)))))
					(:wild (static-q ((+rx_any))))
					(:class
						(if (eql (first token) "^")
							(defq n :t token (rest token))
							(defq n :nil))
						(setq token (char-class token))
						(cache (if n
								(static-qq ((,+rx_out ,token)))
								(static-qq ((,+rx_in ,token))))))
					(:assert (case token
							("^" (static-q ((+rx_bol))))
							("$" (static-q ((+rx_eol))))
							("!" (static-q ((+rx_word))))))
					(:lrb (cache (static-qq ((,+rx_open ,token)))))
					(:rrb (cache (static-qq ((,+rx_close ,token)))))
					(:op (defq a (pop stack))
						(and (find (first token) +op_chars) (notany (# (<= (first %0) +rx_any)) a)
							(throw "Regexp bad operator !" token))
						(case token
							((+op_cat +op_tac) (cat (pop stack) a))
							("|" (defq b (pop stack) ob (+ (length b) 2) oa (inc (length a)))
								(cat (cache `((,+rx_split ,ob 1))) b (cache `((,+rx_split ,oa))) a))
							("?" (defq oa (inc (length a)))
								(cat (cache `((,+rx_split ,oa 1))) a))
							("??" (defq oa (inc (length a)))
								(cat (cache `((,+rx_split 1 ,oa))) a))
							("*" (defq la (length a) oa (+ la 2) ob (neg (inc la)))
								(cat (cache `((,+rx_split ,oa 1))) a (cache `((,+rx_split ,ob)))))
							("*?" (defq la (length a) oa (+ la 2) ob (neg (inc la)))
								(cat (cache `((,+rx_split 1 ,oa))) a (cache `((,+rx_split ,ob)))))
							("+" (defq ob (neg (length a)))
								(cat a (cache `((,+rx_split 1 ,ob)))))
							("+?" (defq ob (neg (length a)))
								(cat a (cache `((,+rx_split ,ob 1)))))))))) postfix_output) (pop stack))

(defun first-set (meta)
	; (first-set meta) -> :nil | (:in class) | (:out class)
	;the characters a match can begin with: every way out of the start that
	;takes no character, across splits, alternatives, groups and asserts,
	;to the tests it reaches. Their classes together, :in, or the one class
	;a [^...] is not, :out, so the places a match may start are found by
	;one (bskipn) or (bskip). :nil when a match may begin with any
	;character, . or a mix with a [^...], or may take none at all
	(defq todo (list 0) seen (list) ins (list) outs (list) ok :t l (length meta))
	(while (and ok (defq i (pop todo)))
		(cond
			((find i seen))
			((>= i l) (setq ok :nil))
			(:t (push seen i)
				(defq elem (elem-get meta i) kind (first elem))
				(cond
					;a split, every way on
					((= kind +rx_split) (each! (# (push todo (+ i %0))) (list elem) 1))
					;an assert or a group's edge, taken as passed, the next
					((> kind +rx_split) (push todo (inc i)))
					((= kind +rx_any) (setq ok :nil))
					((= kind +rx_in) (push ins (second elem)))
					((push outs (second elem)))))))
	(cond
		((not ok) :nil)
		((empty? outs)
			(defq chars (list))
			(each (# (each (# (unless (find %0 chars) (push chars %0))) %0)) ins)
			(list :in (apply (const cat) (sort chars))))
		((and (empty? ins) (= (length outs) 1)) (list :out (first outs)))))

(defun program (graph)
	; (program graph) -> (prog classes)
	;the graph as the native runs it, four longs an element, its kind and
	;what it takes, a class as its place in the list of classes
	(defq prog (nums) classes (list))
	(defun class-at (cls)
		(ifn (find cls classes) (dec (length (push classes cls)))))
	(each (lambda (elem)
			(defq kind (first elem) a 0 b 0 c 0)
			(cond
				((<= kind +rx_out) (setq a (class-at (second elem))))
				((= kind +rx_split)
					(setq a (dec (length elem)) b (second elem))
					(if (= a 2) (setq c (third elem))))
				((= kind +rx_word) (setq a (class-at +char_class_not_whole_word)))
				((>= kind +rx_open) (setq a (second elem))))
			(push prog kind a b c))
		graph)
	(list prog classes))

(defun search (native text prog classes start groups)
	; (search native text prog classes start groups) -> (list submatches {-1 | end})
	;each of the groups in a match, one that took no part in it (-1 -1)
	(if (defq found (native text prog classes start (* groups 2)))
		(list (partition (slice found 1 -1) 2) (first found))
		(list (list) -1)))

(defclass Regexp (&optional num_buckets) (Search)
	; (Regexp [num_buckets]) -> regexp
	(def this :meta_cache (Fmap num_buckets))

	(defmethod :compile (pattern &optional whole_words)
		; (. regexp :compile pattern [whole_words]) -> :nil | meta
		;the pattern is made group 0. For whole words the word break tests
		;go outside that group, so they apply to the pattern as a whole, not
		;just to its first and last alternatives.
		(raise :meta_cache)
		(setq pattern (if whole_words (cat "!(" pattern ")!") (cat "(" pattern ")")))
		(unless (defq meta (. meta_cache :find pattern))
			;the graph, and where in a text a match of it may start
			(setq meta (catch (progn (defq tokens (tokenize pattern)
							graph (compile (postfix tokens)))
						(bind '(prog classes) (program graph))
						;the native that runs the program, lib/text/lisp.vp, looked up
						;here, when a pattern is first used, and not as this file is
						;read: every task reads it, root.inc imports it, and an install
						;runs before the native is made
						(list (first-set graph) prog classes
							(reduce (# (if (eql %1 :lrb) (inc %0) %0)) (second tokens) 0)
							(ffi "lib/text/regexp_search"))) :t))
			(. meta_cache :insert pattern meta))
		(if (eql meta :t) :nil meta))

	(defmethod :match? (text meta)
		; (. regexp :match? text meta) -> :t | :nil
		(if (str? meta) (setq meta (. this :compile meta)))
		(defq out :nil)
		(when meta
			(bind '(first_set prog classes groups native) meta)
			(cond
				((eql text "")
					(if (>= (second (search native "" prog classes 0 groups)) 0)
						(setq out :t)))
				(first_set
					;only where a match may begin, found by one native skip
					(bind '(way cls) first_set)
					(defq j 0)
					(while (< (defq i (if (eql way :in) (bskipn cls text j) (bskip cls text j))) (length text))
						(if (>= (bind '(l j) (search native text prog classes i groups)) i)
							(setq j (length text) out :t)
							(setq j (inc i)))))
				(:t ;do it the hard way :(
					(defq i 0)
					(while (< i (length text))
						(cond
							((>= (bind '(l j) (search native text prog classes i groups)) i)
								(setq i +max_int out :t))
							((++ i))))
					;a pattern that needs no char can still match at the end, $ say
					(unless out
						(if (>= (second (search native text prog classes (length text) groups)) 0)
							(setq out :t))))))
		out)

	(defmethod :search (text meta)
		; (. regexp :search text meta) -> matches
		(if (str? meta) (setq meta (. this :compile meta)))
		(defq out (list))
		(when meta
			(bind '(first_set prog classes groups native) meta)
			(cond
				((eql text "")
					(bind '(l j) (search native "" prog classes 0 groups))
					(if (>= j 0)
						(push out l)))
				(first_set
					;only where a match may begin, found by one native skip
					(bind '(way cls) first_set)
					(defq j 0)
					(while (< (defq i (if (eql way :in) (bskipn cls text j) (bskip cls text j))) (length text))
						(if (>= (bind '(l j) (search native text prog classes i groups)) i)
							(progn
								(push out l)
								(setq j (if (= i j) (inc j) j)))
							(setq j (inc i)))))
				(:t ;do it the hard way :(
					(defq i 0 tl (length text))
					(while (< i tl)
						(cond
							((>= (bind '(l j) (search native text prog classes i groups)) i)
								(push out l)
								(setq i (if (= i j) (inc j) j)))
							((++ i))))
					;a pattern that needs no char can still match at the end, $ say,
					;unless the last match already took the text up to there
					(when (or (empty? out) (/= (second (first (last out))) tl))
						(bind '(l j) (search native text prog classes tl groups))
						(if (>= j tl) (push out l))))))
		out))

;module
(export-classes '(Regexp))
(env-pop)
