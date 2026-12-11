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

(defun plain-literal (tokens)
	; (plain-literal tokens) -> :nil | str
	;the text of a pattern that is nothing but characters, as tokenize gives
	;it inside the group of the whole: its brackets, then characters joined
	;by concatenations, at least one
	(bind '(toks types) tokens)
	(defq inner (slice types 1 -2) chars (list))
	(and (eql (first types) :lrb) (eql (last types) :rrb)
		(every (lambda (tok type)
				(cond
					((eql type :lit) (push chars tok))
					((eql type :op) (find tok (list +op_cat +op_tac)))))
			(slice toks 1 -2) inner)
		(nempty? chars)
		(apply (const cat) chars)))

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
						;where a match may begin, a way and a class for the native, or
						;a plain literal, which the native finds with no program
						(defq first_set (first-set graph)
							way (cond ((nil? first_set) +rx_way_any)
								((eql (first first_set) :in) +rx_way_in) (+rx_way_out))
							cls (if first_set (second first_set) ""))
						(when (defq literal (and (not whole_words) (plain-literal tokens)))
							(setq way +rx_way_literal cls literal))
						;the native that runs the program, lib/text/lisp.vp, looked up
						;here, when a pattern is first used, and not as this file is
						;read: every task reads it, root.inc imports it, and an install
						;runs before the native is made
						(list way cls prog classes
							(* 2 (reduce (# (if (eql %1 :lrb) (inc %0) %0)) (second tokens) 0))
							(ffi "lib/text/regexp_search") (ffi "lib/text/regexp_lines"))) :t))
			(. meta_cache :insert pattern meta))
		(if (eql meta :t) :nil meta))

	(defmethod :match? (text meta)
		; (. regexp :match? text meta) -> :t | :nil
		(if (str? meta) (setq meta (. this :compile meta)))
		(when meta
			(bind '(way cls prog classes slots native &ignore) meta)
			(if (native text prog classes 0 slots way cls) :t)))

	(defmethod :search (text meta)
		; (. regexp :search text meta) -> matches
		;each leftmost match from the end of the last, the native passing over
		;where none may begin; an empty match at the end of the text only if no
		;match ended there
		(if (str? meta) (setq meta (. this :compile meta)))
		(defq out (list))
		(when meta
			(bind '(way cls prog classes slots native &ignore) meta)
			(defq tl (length text) j 0 last_end -1)
			(while (and (<= j tl) (defq found (native text prog classes j slots way cls)))
				(bind '(ms me &ignore) found)
				(cond
					((and (= ms tl) (= last_end tl)) (setq j (inc tl)))
					(:t (push out (partition (slice found 2 -1) 2))
						(setq last_end me j (if (= ms me) (inc me) me))))))
		out)

	(defmethod :search_lines (lines meta)
		; (. regexp :search_lines lines meta) -> (matches ...)
		;the matches of each line, as :search gives them, every line searched
		;in one native call: its matches in one nums, each its line, start,
		;end and slots
		(if (str? meta) (setq meta (. this :compile meta)))
		(defq out (map (lambda (&ignore) (list)) lines))
		(when meta
			(bind '(way cls prog classes slots & native_lines) meta)
			(defq found (native_lines lines prog classes slots way cls)
				step (+ slots 3) k 0 n (length found))
			(while (< k n)
				(push (elem-get out (elem-get found k)) (partition (slice found (+ k 3) (+ k step)) 2))
				(setq k (+ k step))))
		out))

;module
(export-classes '(Regexp))
(env-pop)
