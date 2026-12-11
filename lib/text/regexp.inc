;;;;;;;;;;;;;;;;;;;;;
; regexp search class
;;;;;;;;;;;;;;;;;;;;;

(import "./search.inc")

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
	(defq stack (list))
	(each! (lambda (token type)
			(push stack (case type
					(:lit (cache (static-qq (((bfind s ,token) 1)))))
					(:wild (static-q ((:t 1))))
					(:class
						(if (eql (first token) "^")
							(defq n :t token (rest token))
							(defq n :nil))
						(setq token (char-class token))
						(cache (if n
								(static-qq (((if (bfind s ,token) :nil :t) 1)))
								(static-qq (((bfind s ,token) 1))))))
					(:assert (case token
							("^" (static-q ((:nil (if (<= si 0) 1)))))
							("$" (static-q ((:nil (if (or (>= si tl) (eql (elem-get text si) "\n")) 1)))))
							("!" (static-q ((:nil (if (or (<= si 0) (>= si tl)
													(bfind s +char_class_not_whole_word)
													(bfind (elem-get text si) +char_class_not_whole_word)) 1)))))))
					;a group's edge writes to a copy of the way's trace, the one
					;given it may be another way's too
					(:lrb (cache (static-qq ((:nil
										(progn (defq i (pop (setq trace (cat trace))))
											(while (<= (length trace) ,token) (push trace -1 -1))
											(elem-set (push trace i) ,token si) 1))))))
					(:rrb (cache (static-qq ((:nil
										(progn (elem-set (setq trace (cat trace)) ,token si) 1))))))
					(:op (defq a (pop stack))
						(and (find (first token) +op_chars) (notany (const first) a)
							(throw "Regexp bad operator !" token))
						(case token
							((+op_cat +op_tac) (cat (pop stack) a))
							("|" (defq b (pop stack) ob (+ (length b) 2) oa (inc (length a)))
								(cat (cache `((:nil ,ob 1))) b (cache `((:nil ,oa))) a))
							("?" (defq oa (inc (length a)))
								(cat (cache `((:nil ,oa 1))) a))
							("??" (defq oa (inc (length a)))
								(cat (cache `((:nil 1 ,oa))) a))
							("*" (defq la (length a) oa (+ la 2) ob (neg (inc la)))
								(cat (cache `((:nil ,oa 1))) a (cache `((:nil ,ob)))))
							("*?" (defq la (length a) oa (+ la 2) ob (neg (inc la)))
								(cat (cache `((:nil 1 ,oa))) a (cache `((:nil ,ob)))))
							("+" (defq ob (neg (length a)))
								(cat a (cache `((:nil 1 ,ob)))))
							("+?" (defq ob (neg (length a)))
								(cat a (cache `((:nil ,ob 1)))))))))) postfix_output) (pop stack))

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
				(defq elem (elem-get meta i) test (first elem))
				(cond
					((nil? test)
						;a split, an assert or a group's edge, every way on, one
						;that is worked out as it runs taken as the 1 it gives
						(each! (# (push todo (+ i (if (num? %0) %0 1)))) (list elem) 1))
					((eql test :t) (setq ok :nil))
					((eql (first test) (const bfind)) (push ins (third test)))
					((push outs (third (second test))))))))
	(cond
		((not ok) :nil)
		((empty? outs)
			(defq chars (list))
			(each (# (each (# (unless (find %0 chars) (push chars %0))) %0)) ins)
			(list :in (apply (const cat) (sort chars))))
		((and (empty? ins) (= (length outs) 1)) (list :out (first outs)))))

(defun insertelem (meta next seen trace elem)
	;each way on from elem carries its trace: a group's edge writes to a
	;copy, so a way tried and given up leaves nothing in another's
	(defq stack (map! (# (list %0 trace)) (list elem) 1) index (last trace) matched :nil)
	(while (defq item (pop stack))
		(bind '(offset trace) item)
		;offsets can be expressions !
		(if (setq offset (eval offset))
			(if (= (defq new_index (+ index offset)) (length meta))
				;stopped, so matched something !
				(progn
					(setq end si end_trace trace matched :t stack (list)))
				;not stopped
				(if (first (defq elem (elem-get meta new_index)))
					;not a split
					(unless (find new_index seen)
						(push seen new_index)
						(push next (push (most trace) new_index)))
					;a split
					(each! (# (if (setq %0 (eval %0)) (push stack (list (+ offset %0) trace))))
						(list elem) 1))))) matched)

(defun insertelem-no-trace (meta next index elem)
	(defq stack (rest elem) matched :nil)
	(while (defq offset (pop stack))
		;offsets can be expressions !
		(if (setq offset (eval offset))
			(if (= (defq new_index (+ index offset)) (length meta))
				;stopped, so matched something !
				(setq end si matched :t stack (list))
				;not stopped
				(if (first (defq elem (elem-get meta new_index)))
					;not a split
					(unless (find new_index next) (push next new_index))
					;a split
					(each! (# (if (setq %0 (eval %0)) (push stack (+ offset %0))))
						(list elem) 1))))) matched)

(defun firstelem (meta current)
	(if (first (defq elem (first meta)))
		;not a split
		(push current (nums 0))
		;a split
		(insertelem meta current (list) (nums 0) elem)
		current))

(defun firstelem-no-trace (meta current)
	(if (first (defq elem (first meta)))
		;not a split
		(push current 0)
		;a split
		(insertelem-no-trace meta current 0 elem)
		current))

(defun search (text meta start &optional groups)
	; (search text meta start [groups]) -> (list submatches {-1 | end})
	;each of the groups in a match, one that took no part in it (-1 -1)
	(defq end -1 end_trace (nums 0) tl (length text)
		si start s (if (<= si 0) " " (elem-get text (dec si)))
		current (firstelem meta (list)) seen (list) next (list))
	(some! (lambda (s) (defq si (inc (!)))
			;for each current trace
			(defq matched :nil)
			(each (lambda (tr)
					(unless matched
						(if (eval (first (defq elem (elem-get meta (last tr)))))
							;matched text char, so insert next traces
							(if (insertelem meta next seen tr elem)
								(setq matched :t))))) current)
			;swap to new traces
			(defq tmp current)
			(setq current next next tmp)
			(clear next seen)
			;break out if no traces
			(= (length current) 0))
		(list text) :nil start)
	(pop end_trace)
	(if (>= end 0) (while (< (length end_trace) (* (ifn groups 0) 2)) (push end_trace -1 -1)))
	(list (partition end_trace 2) end))

(defun match (text meta start)
	; (match text meta start) -> -1 | end
	(defq end -1 tl (length text) trace (nums 0)
		si start s (if (<= si 0) " " (elem-get text (dec si)))
		current (firstelem-no-trace meta (list)) next (list))
	(some! (lambda (s) (defq si (inc (!)))
			;for each current index
			(defq matched :nil)
			(each (lambda (idx)
					(unless matched
						(if (eval (first (defq elem (elem-get meta idx))))
							;matched text char, so insert next index
							(if (insertelem-no-trace meta next idx elem)
								(setq matched :t))))) current)
			;swap to new indices
			(defq tmp current)
			(setq current next next (clear tmp))
			;break out if no traces OR found any match !
			(or (/= end -1) (= (length current) 0)))
		(list text) :nil start) end)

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
						(list (first-set graph) graph
							(reduce (# (if (eql %1 :lrb) (inc %0) %0)) (second tokens) 0))) :t))
			(. meta_cache :insert pattern meta))
		(if (eql meta :t) :nil meta))

	(defmethod :match? (text meta)
		; (. regexp :match? text meta) -> :t | :nil
		(if (str? meta) (setq meta (. this :compile meta)))
		(defq out :nil)
		(when meta
			(bind '(first_set meta &ignore) meta)
			(cond
				((eql text "")
					(if (>= (second (search "" meta 0)) 0)
						(setq out :t)))
				(first_set
					;only where a match may begin, found by one native skip
					(bind '(way cls) first_set)
					(defq j 0)
					(while (< (defq i (if (eql way :in) (bskipn cls text j) (bskip cls text j))) (length text))
						(if (>= (bind '(l j) (search text meta i)) i)
							(setq j (length text) out :t)
							(setq j (inc i)))))
				(:t ;do it the hard way :(
					(defq i 0)
					(while (< i (length text))
						(cond
							((>= (bind '(l j) (search text meta i)) i)
								(setq i +max_int out :t))
							((++ i))))
					;a pattern that needs no char can still match at the end, $ say
					(unless out
						(if (>= (second (search text meta (length text))) 0)
							(setq out :t))))))
		out)

	(defmethod :search (text meta)
		; (. regexp :search text meta) -> matches
		(if (str? meta) (setq meta (. this :compile meta)))
		(defq out (list))
		(when meta
			(bind '(first_set meta groups) meta)
			(cond
				((eql text "")
					(bind '(l j) (search "" meta 0 groups))
					(if (>= j 0)
						(push out l)))
				(first_set
					;only where a match may begin, found by one native skip
					(bind '(way cls) first_set)
					(defq j 0)
					(while (< (defq i (if (eql way :in) (bskipn cls text j) (bskip cls text j))) (length text))
						(if (>= (bind '(l j) (search text meta i groups)) i)
							(progn
								(push out l)
								(setq j (if (= i j) (inc j) j)))
							(setq j (inc i)))))
				(:t ;do it the hard way :(
					(defq i 0 tl (length text))
					(while (< i tl)
						(cond
							((>= (bind '(l j) (search text meta i groups)) i)
								(push out l)
								(setq i (if (= i j) (inc j) j)))
							((++ i))))
					;a pattern that needs no char can still match at the end, $ say,
					;unless the last match already took the text up to there
					(when (or (empty? out) (/= (second (first (last out))) tl))
						(bind '(l j) (search text meta tl groups))
						(if (>= j tl) (push out l))))))
		out))

;module
(export-classes '(Regexp))
(env-pop)
