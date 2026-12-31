;;;;;;;;;;;;;;;;;;;;;
; regexp search class
;;;;;;;;;;;;;;;;;;;;;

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

(defun empty-one ()
	;an alternative or a group with nothing in it, that takes nothing
	(concat?)
	(output :empty "")
	(setq concat +op_cat))

(defun cache (elem) ;graph element cache
	(memoize (str elem) elem 11))

;the characters that repeat what is before them
(defq +rep_chars "+*?")

(defun esc-class (c)
	; (esc-class c) -> :nil | (:class chars) | (:not_class chars)
	;the class of characters an escape stands for, if it does
	(case c
		("s" (list :class +char_class_white_space))
		("S" (list :not_class +char_class_white_space))
		("d" (list :class +char_class_digit))
		("D" (list :not_class +char_class_digit))
		("l" (list :class +char_class_lower))
		("u" (list :class +char_class_upper))
		("a" (list :class +char_class_alpha))
		("p" (list :class +char_class_alpha_num))
		("w" (list :class +char_class_word))
		("W" (list :not_class +char_class_word))
		("x" (list :class +char_class_hex))
		(:t :nil)))

(defun esc-char (c)
	; (esc-char c) -> char
	;the character an escape that is no class stands for, itself if no other
	(case c
		("q" "\q")
		("r" "\r")
		("f" "\f")
		("v" "\v")
		("n" "\n")
		("t" "\t")
		(:t c)))

(defun read-class (line i)
	; (read-class line i) -> (type chars end)
	;the class in brackets whose first character is at i, its characters in
	;order, and where its ] is. A ] is of it if it is the first, a - if it
	;is the first or the last or beside a class, and an escape is as it is
	;outside, but \b, a backspace
	(defq type :class n (length line) chars (list) first_at i done :nil
		one (lambda ()
			;the character or class at i, and on past it
			(if (>= i n) (throw "Regexp class not closed !" line))
			(defq c (elem-get line i))
			(++ i)
			(cond
				((nql c "\\") c)
				((>= i n) (throw "Regexp class not closed !" line))
				(:t (setq c (elem-get line i))
					(++ i)
					(cond
						((eql c "b") "\b")
						((esc-class c))
						((esc-char c)))))))
	(and (< i n) (eql (elem-get line i) "^")
		(setq type :not_class first_at (++ i)))
	(until done
		(cond
			((and (< first_at i n) (eql (elem-get line i) "]")) (setq done :t))
			(:t (defq from (one) at i)
				(cond
					((list? from)
						(bind '(kind members) from)
						(if (eql kind :class)
							(each (# (push chars %0)) members)
							(each! (# (unless (find (defq c (char (!))) members) (push chars c))) '() 0 256)))
					((and (< (inc i) n) (eql (elem-get line i) "-") (nql (elem-get line (inc i)) "]")
							(progn (++ i) (str? (defq to (one)))))
						(if (< (code to) (code from)) (throw "Regexp class range !" line))
						(each! (# (push chars (char (!)))) '() (code from) (inc (code to))))
					(:t (setq i at)
						(push chars from))))))
	(list type (apply (const cat) (usort chars)) i))

(defun tokenize (line)
	(defq state :space concat :nil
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
						(unless (eql concat +op_cat)
							(if (nql c "|") (throw "Regexp bad operator !" c))
							(empty-one))
						(if (and (find c "+*?") (< (inc i) l) (eql (elem-get line (inc i)) "?"))
							(progn
								(output :op (cat c "?"))
								(++ i))
							(output :op c))
						(setq concat (elem-get (static-q (+op_cat +op_cat +op_cat :nil)) _)))
					((defq _ (is-bracket-char? c))
						(and (eql c ")") (nql concat +op_cat) (empty-one))
						(concat? (elem-get (list concat +op_tac) _))
						(output (elem-get '(:lrb :rrb) _) c)
						(setq concat (elem-get (static-q (+op_tac +op_cat)) _)))
					((is-assert-char? c)
						(concat?)
						(output :assert c)
						(setq concat +op_cat))
					((eql c "[")
						(concat?)
						(bind '(type chars end) (read-class line (inc i)))
						(output type chars)
						(setq concat +op_cat i end))
					((eql c ".")
						(concat?)
						(output :wild c)
						(setq concat +op_cat))
					(:t (concat?)
						(output :lit c)
						(setq concat +op_cat))))
			(:esc
				(defq is_class (esc-class c))
				(cond
					((find c "bB") (output :assert c))
					(is_class (output (first is_class) (second is_class)))
					((output :lit (esc-char c))))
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
					(:class (cache (static-qq ((,+rx_in ,token)))))
					(:empty '())
					(:not_class (cache (static-qq ((,+rx_out ,token)))))
					(:assert (case token
							("^" (static-q ((+rx_bol +rx_text))))
							("$" (static-q ((+rx_eol))))
							("!" (static-q ((+rx_word +rx_edge_whole))))
							("b" (static-q ((+rx_word +rx_edge_is))))
							("B" (static-q ((+rx_word +rx_edge_not))))))
					(:lrb (cache (static-qq ((,+rx_open ,token)))))
					(:rrb (cache (static-qq ((,+rx_close ,token)))))
					(:op (defq a (pop stack))
						(and (find (first token) +rep_chars) (notany (# (<= (first %0) +rx_any)) a)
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

(defun in-lines (graph)
	; (in-lines graph) -> graph
	;the graph with no test that takes a line feed, and its ^ the start of any
	;line. A line has no line feed in it, so it is matched as it was, and in
	;a text of many no match goes from one line on to the next
	(map (lambda (elem)
			(bind '(kind &optional cls &ignore) elem)
			(cond
				((= kind +rx_any) (list +rx_out +char_class_lf))
				((= kind +rx_bol) (list kind +rx_line))
				((and (= kind +rx_in) (find "\n" cls)) (list kind (apply (const cat) (cat (list "") (split cls "\n")))))
				((and (= kind +rx_out) (not (find "\n" cls))) (list kind (apply (const cat) (sort (cat (list "\n") (map (const identity) cls))))))
				(elem)))
		graph))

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

(defun plain-words (tokens)
	; (plain-words tokens) -> (str ...)
	;the texts of a pattern that is one plain literal or another, in their
	;order, none if it is not
	(bind '(toks types) tokens)
	(defq words (list "") plain (some! (lambda (tok type)
			(cond
				((eql type :lit) (push words (cat (pop words) tok)))
				((nql type :op) :nil)
				((eql tok "|") (push words ""))
				((find tok (list +op_cat +op_tac)))))
		(list toks types) :t 1 -2))
	(if (and plain (> (length words) 1) (every (const nempty?) words)) words (list)))

(defun words-tables (words)
	; (words-tables words) -> str
	;for each character the words it is the first of, a bit each, then those
	;it is the second of, any if there is none: a place none has a bit of in
	;both is not looked at again. Past eight words the bits are shared
	(defq firsts (map! (# 0) '() 0 256) seconds (cat firsts))
	(each (lambda (word)
			(defq bit (<< 1 (logand (!) 7)) at (code (first word)))
			(elem-set firsts at (logior bit (elem-get firsts at)))
			(cond
				((defq next (second word))
					(elem-set seconds (code next) (logior bit (elem-get seconds (code next)))))
				(:t (setq seconds (map (# (logior bit %0)) seconds)))))
		words)
	(apply (const cat) (map (const char) (cat firsts seconds))))

(defun required-literal (tokens)
	; (required-literal tokens) -> str
	;the longest run of characters every match of the pattern holds, "" if
	;none: characters joined at the top of the pattern, inside the group of
	;the whole, each taken at least once, a run ended by one repeated, a
	;class, any, an assert or a group, and none at all if the top is an
	;alternative
	(bind '(toks types) tokens)
	(defq depth 0 run "" best "" alt :nil n (length toks) i 0)
	(while (< i n)
		(defq tok (elem-get toks i) type (elem-get types i)
			next (if (< (inc i) n) (elem-get toks (inc i)) ""))
		(case type
			(:lrb (++ depth) (setq run ""))
			(:rrb (-- depth) (setq run ""))
			(:lit
				(when (= depth 1)
					(cond
						((find next '("*" "?" "*?" "??")) (setq run ""))
						(:t (setq run (cat run tok))
							(if (> (length run) (length best)) (setq best run))
							(if (find next '("+" "+?")) (setq run ""))))))
			(:op (and (= depth 1) (eql tok "|") (setq alt :t)))
			(:t (if (= depth 1) (setq run ""))))
		(++ i))
	(if alt "" best))

;the most patterns an engine keeps compiled
(defq +metas_kept 256)

;a table with no character in it, and the byte of one that is
(defq +class_none (apply (const cat) (map! (# (char 0)) '() 0 256)) +class_has (char 1))

(defun class-table (cls)
	; (class-table cls) -> str
	;a class as a byte for each character there is, 1 one of the class, so
	;the native looks a character up, no search. A chain's literal is in
	;the list of classes too, its characters in any order
	(defq from 0 out (list ""))
	(each (# (defq to (code %0))
			(push out (slice +class_none from to) +class_has)
			(setq from (inc to)))
		(usort (map (const identity) cls)))
	(apply (const cat) (push out (slice +class_none from -1))))

(defun class-at (cls classes)
	; (class-at cls classes) -> index
	;the place of a class in the list of classes, put on its end if new
	(ifn (find cls classes) (dec (length (push classes cls)))))

(defun split-is? (elem a &optional b)
	; (split-is? elem a [b]) -> :t | :nil
	;the element a split of these ways on, one or two
	(and (= (first elem) +rx_split)
		(if b
			(and (= (length elem) 3) (= (second elem) a) (= (third elem) b))
			(and (= (length elem) 2) (= (second elem) a)))))

(defun chain-steps (graph)
	; (chain-steps graph) -> :nil | steps
	;the graph as a chain of steps, each (kind arg min max lazy), when it is
	;nothing but tests, each once or repeated by +, *, ? or their lazy
	;forms, asserts and groups' edges: no alternative, no group repeated
	(defq steps (list) i 0 l (length graph) none '(-1))
	(while (and steps (< i l))
		(defq elem (elem-get graph i) kind (first elem)
			n1 (if (< (inc i) l) (elem-get graph (inc i)) none)
			n2 (if (< (+ i 2) l) (elem-get graph (+ i 2)) none))
		(cond
			((<= kind +rx_any)
				(defq cls (if (= kind +rx_any) "" (second elem)))
				(cond
					((split-is? n1 1 -1) (push steps (list kind cls 1 -1 :nil)) (setq i (+ i 2)))
					((split-is? n1 -1 1) (push steps (list kind cls 1 -1 :t)) (setq i (+ i 2)))
					((push steps (list kind cls 1 1 :nil)) (++ i))))
			((or (split-is? elem 3 1) (split-is? elem 1 3))
				(cond
					((and (<= (first n1) +rx_any) (split-is? n2 -2))
						(push steps (list (first n1) (if (= (first n1) +rx_any) "" (second n1))
							0 -1 (= (second elem) 1)))
						(setq i (+ i 3)))
					((setq steps :nil))))
			((or (split-is? elem 2 1) (split-is? elem 1 2))
				(cond
					((<= (first n1) +rx_any)
						(push steps (list (first n1) (if (= (first n1) +rx_any) "" (second n1))
							0 1 (= (second elem) 1)))
						(setq i (+ i 2)))
					((setq steps :nil))))
			((= kind +rx_split) (setq steps :nil))
			((or (= kind +rx_bol) (>= kind +rx_word)) (push steps (list kind (second elem) 0 0 :nil)) (++ i))
			((push steps (list kind "" 0 0 :nil)) (++ i))))
	steps)

(defun chain-disjoint? (a b)
	; (chain-disjoint? a b) -> :t | :nil
	;two tests that no character passes both of
	(bind '(ka ca &ignore) a)
	(bind '(kb cb &ignore) b)
	(cond
		((or (= ka +rx_any) (= kb +rx_any)) :nil)
		((and (= ka +rx_in) (= kb +rx_in)) (notany (# (find %0 cb)) ca))
		((= ka +rx_in) (every (# (find %0 cb)) ca))
		((= kb +rx_in) (every (# (find %0 ca)) cb))))

(defun edge-class (edge)
	; (edge-class edge) -> chars
	;what a word's edge looks for, a whole word's what is not of one, \b and
	;\B the characters of a word
	(if (= edge +rx_edge_whole) +char_class_not_whole_word +char_class_word))

(defun chain-follow (steps i)
	; (chain-follow steps i) -> :nil | :t | :end | :assert
	;what follows step i, a test taking a count of characters it chooses:
	;:t a test that must take one, :end the end with only groups' edges
	;between, :assert the end past an assert; :nil if a shorter count could
	;let a match on that the longest would not, a test it is not disjoint
	;from, ^, $ of a test that takes a line feed, or a word's edge of one
	;that may take none, or that takes some of a word and some not, or \B
	(defq x (elem-get steps i) j (inc i) n (length steps) out :none pure :t)
	(bind '(xk xc xmin &ignore) x)
	(while (eql out :none)
		(cond
			((>= j n) (setq out (if pure :end :assert)))
			(:t (bind '(k c mn &ignore) (elem-get steps j))
				(cond
					((>= k +rx_open) (++ j))
					((= k +rx_bol) (setq out :nil))
					((= k +rx_eol)
						(setq pure :nil)
						(if (cond ((= xk +rx_any)) ((= xk +rx_in) (find "\n" xc)) ((not (find "\n" xc))))
							(setq out :nil) (++ j)))
					((= k +rx_word)
						(setq pure :nil)
						(defq edge_cls (edge-class c))
						(if (and (= xk +rx_in) (> xmin 0) (/= c +rx_edge_not)
								(or (notany (# (find %0 edge_cls)) xc)
									(and (= c +rx_edge_is) (every (# (find %0 edge_cls)) xc))))
							(++ j) (setq out :nil)))
					((not (chain-disjoint? x (elem-get steps j))) (setq out :nil))
					((= mn 0) (++ j))
					((setq out :t))))))
	out)

(defun chain (graph)
	; (chain graph) -> :nil | (prog classes looked)
	;the graph as a chain the native runs with no thread and no step taken
	;back, four longs a step: a test its class, then the fewest and most it
	;takes, -1 no most; a literal of two or more characters its class, the
	;text; a group's edge its slot; a word's edge the class of no word. :nil
	;unless every test that chooses its count is followed by what makes its
	;longest count the only one that can match, chain-follow, a lazy one by
	;a test that must take a character, or by the end, where it takes fewest.
	;The classes a character is looked up in come first, looked of them, then
	;the literals' texts, that need no table
	(when (defq steps (chain-steps graph))
		(each (lambda (step)
				(bind '(k c mn mx lazy) step)
				(when (and steps (<= k +rx_any) (/= mn mx))
					(defq f (chain-follow steps (!)))
					(cond
						((nil? f) (setq steps :nil))
						((not lazy))
						((eql f :t))
						((eql f :end) (elem-set step 3 mn))
						((setq steps :nil)))))
			steps))
	(when steps
		;runs of single characters a literal each
		(defq out (list) run (list))
		(each (lambda (step)
				(bind '(k c mn mx &ignore) step)
				(cond
					((and (= k +rx_in) (= mn mx 1) (= (length c) 1)) (push run c))
					(:t (if (nempty? run) (push out (list :lit (apply (const cat) run) 1 1)))
						(clear run)
						(push out step))))
			steps)
		(if (nempty? run) (push out (list :lit (apply (const cat) run) 1 1)))
		(defq prog (nums) classes (list))
		(each (lambda ((k c mn mx &ignore))
				(cond
					((eql k :lit) (if (= (length c) 1) (class-at c classes)))
					((<= k +rx_out) (if (/= mx 0) (class-at c classes)))
					((= k +rx_word) (class-at (edge-class c) classes))))
			out)
		(defq looked (length classes))
		(each (lambda (step)
				(bind '(k c mn mx &ignore) step)
				(cond
					((eql k :lit)
						(if (= (length c) 1)
							(push prog +rx_in (class-at c classes) 1 1)
							(push prog +rx_lit (class-at c classes) 0 0)))
					;a test that takes none is no step
					((<= k +rx_any) (if (/= mx 0) (push prog k (if (= k +rx_any) 0 (class-at c classes)) mn mx)))
					((= k +rx_word) (push prog k (class-at (edge-class c) classes) c 0))
					((or (= k +rx_bol) (>= k +rx_open)) (push prog k c 0 0))
					((push prog k 0 0 0))))
			out)
		(list prog classes looked)))

(defun program (graph)
	; (program graph) -> (prog classes)
	;the graph as the native runs it, four longs an element, its kind and
	;what it takes, a class as its place in the list of classes
	(defq prog (nums) classes (list))
	(each (lambda (elem)
			(defq kind (first elem) a 0 b 0 c 0)
			(cond
				((<= kind +rx_out) (setq a (class-at (second elem) classes)))
				((= kind +rx_split)
					(setq a (dec (length elem)) b (second elem))
					(if (= a 2) (setq c (third elem))))
				((= kind +rx_word) (setq b (second elem) a (class-at (edge-class b) classes)))
				((or (= kind +rx_bol) (>= kind +rx_open)) (setq a (second elem))))
			(push prog kind a b c))
		graph)
	(list prog classes))

(defclass Regexp (&optional num_buckets) :nil
	; (Regexp [num_buckets]) -> regexp
	;the engine of every search of a text: a pattern compiled, :compile, or
	;a text found as it is, :literal, its meta given to :match?, :search and
	;:search_lines; a meta of :nil finds nothing
	(def this :meta_cache (Fmap num_buckets) :literal_cache (Fmap num_buckets))

	(defmethod :compile (pattern &optional whole_words lines)
		; (. regexp :compile pattern [whole_words lines]) -> :nil | meta
		;the pattern is made group 0. For whole words the word break tests
		;go outside that group, so they apply to the pattern as a whole, not
		;just to its first and last alternatives. For lines no match goes
		;over the end of one, so a text of many is searched as it is
		(raise :meta_cache)
		(setq pattern (if whole_words (cat "!(" pattern ")!") (cat "(" pattern ")")))
		(defq key (if lines (cat pattern "\n") pattern))
		(unless (defq meta (. meta_cache :find key))
			;the graph, and where in a text a match of it may start
			(setq meta (catch (progn (defq tokens (tokenize pattern)
							graph (compile (postfix tokens)) graph (if lines (in-lines graph) graph))
						(bind '(prog classes) (program graph))
						;where a match may begin, a way and a class for the native, or
						;a plain literal, which the native finds with no program
						(defq first_set (first-set graph) tier +rx_tier_program
							way (cond ((nil? first_set) +rx_way_any)
								((eql (first first_set) :in) +rx_way_in) (+rx_way_out))
							cls (if first_set (second first_set) "")
							literal (if whole_words :nil (plain-literal tokens))
							looked (length classes))
						(cond
							((and literal (nand lines (find "\n" literal)))
								(setq tier +rx_tier_literal cls literal))
							;a chain, its steps run in turn and none taken back
							((defq steps (chain graph))
								(bind '(prog classes looked) steps)
								(setq tier +rx_tier_chain)))
						(defq words (if (or whole_words (/= tier +rx_tier_program)) (list) (plain-words tokens)))
						(and lines (some (# (find "\n" %0)) words) (setq words (list)))
						;what every match holds, that a text must hold to be run, of a
						;pattern that runs its program, and for (lines-matching) of any
						(defq held (if (= tier +rx_tier_literal) "" (required-literal tokens))
							need (if (= tier +rx_tier_program) held ""))
						;the natives that run it, lib/text/lisp.vp, looked up here, when
						;a pattern is first used, and not as this file is read: every
						;task reads it, root.inc imports it, and a node of an image
						;older than them must start, to build. An install's image
						;holds them, lib/asm/boot_image.inc. They are given the whole of it
						(list (ffi "lib/text/regexp_search") (ffi "lib/text/regexp_lines")
							way cls prog classes
							(* 2 (reduce (# (if (eql %1 :lrb) (inc %0) %0)) (second tokens) 0))
							tier need
							;a plain literal looks nothing up
							(cond
								((= tier +rx_tier_literal) "")
								((nempty? words) (words-tables words))
								((apply (const cat) (map (const class-table) (cat (list cls) (slice classes 0 looked))))))
							;its own native code, (regexp-native), none yet
							words 0 held)) :t))
			;every task of a node has the one engine, that is there as long as
			;the node is: full, it starts again. A meta in use is its user's too
			(when (>= (. meta_cache :size) +metas_kept)
				(. meta_cache :empty)
				(. (get :literal_cache this) :empty))
			(. meta_cache :insert key meta))
		(if (eql meta :t) :nil meta))

	(defmethod :literal (text)
		; (. regexp :literal text) -> meta
		;the compiled pattern that finds a text as it is, every character
		;itself, cached by the text. An empty text is never found: its meta is
		;the empty pattern's told it may begin only with a character of no
		;class, so the first skip of a run goes to the end of every text
		(raise :literal_cache)
		(unless (defq meta (. literal_cache :find text))
			(setq meta (if (eql text "")
					(cat (slice (defq empty (. this :compile "")) 0 2) (list +rx_way_in "") (slice empty 4 9)
						(list +class_none (list) 0 ""))
					(. this :compile (escape-regexp text))))
			(. literal_cache :insert text meta))
		meta)

	(defmethod :match? (text meta)
		; (. regexp :match? text meta) -> :t | :nil
		(if (str?? meta) (setq meta (. this :compile meta)))
		(if meta ((first meta) text meta 0)))

	(defmethod :search (text meta)
		; (. regexp :search text meta) -> matches
		;each leftmost match from the end of the last, the native passing over
		;where none may begin; an empty match at the end of the text only if no
		;match ended there
		(if (str?? meta) (setq meta (. this :compile meta)))
		(if meta ((first meta) text meta 1) (list)))

	(defmethod :search_lines (lines meta)
		; (. regexp :search_lines lines meta) -> (matches ...)
		;the matches of each line, as :search gives them, every line searched
		;in one native call
		(if (str?? meta) (setq meta (. this :compile meta)))
		(if meta ((second meta) lines meta) (map (lambda (&ignore) (list)) lines))))

;module
(export-classes '(Regexp))
(env-pop)
