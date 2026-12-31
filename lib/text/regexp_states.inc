;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a regexp's program as states, every one worked out
;
; At any place in a text the ways a match could be part way through are one
; of a few sets, and the next character takes each to another. All of them
; are found here before any text is looked at, so what runs them,
; (rx-walk) of lib/text/regexp_scan.inc, does no more a character than go
; on to the next. Two machines are made of a program: one from the first
; character on, that finds the end of the leftmost match, its ways in the
; order they are to be taken in, and one from that end back, that finds its
; start. The groups of a match are not in either.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././class/struct.inc")
(import "./charclass.inc")
(import "./regexp_ops.inc")

;module
(env-push)

;what an assert asks of the character either side of a place: a line feed,
;one of a word as \b has it, one that ends a ChrysaLisp word, or none, the
;text's edge
(bits +beside 0 (bit line word whole edge))

;the most states a machine is worth making of, the most rows of the two, so
;that their code is under the 64KB a function may be, the state that is none,
;and how many characters there are
(defq +states_most 250 +rows_most 1600 +state_none -1 +char_codes 256)

(defun char-kinds (classes)
	; (char-kinds classes) -> (kinds firsts)
	;the kind of each character there is, two that no class tells apart of
	;one kind, and the first of each. The 0 is by itself, the first kind, as
	;it is what is past the end of a text
	(defq kinds (map! (lambda () (min (!) 1)) '() 0 +char_codes) made 2 firsts (list))
	(each (lambda (cls)
			(defq moved (map! (lambda () -1) '() 0 made))
			(each (# (defq c (code %0) k (elem-get kinds c))
					(when (= (elem-get moved k) -1)
						(elem-set moved k made)
						(++ made))
					(elem-set kinds c (elem-get moved k))) cls)) classes)
	(defq order (map! (lambda () -1) '() 0 made))
	(list (map (lambda (k)
				(when (= (elem-get order k) -1)
					(elem-set order k (length firsts))
					(push firsts (!)))
				(elem-get order k)) kinds)
		firsts))

(defun char-beside (c)
	; (char-beside code) -> bits
	(defq c (char c))
	(logior (if (eql c "\n") +beside_line 0)
		(if (bfind c +char_class_word) +beside_word 0)
		(if (bfind c +char_class_not_whole_word) +beside_whole 0)))

(defun assert-asks (elem)
	; (assert-asks elem) -> (before after)
	;what an element asks of the character before a place, and after
	(bind '(kind a edge &ignore) elem)
	(cond
		((= kind +rx_bol) (list (if (= a +rx_text) +beside_edge (bit-mask +beside_edge +beside_line)) 0))
		((= kind +rx_eol) (list 0 (bit-mask +beside_edge +beside_line)))
		((/= kind +rx_word) (list 0 0))
		((= edge +rx_edge_whole) (list (bit-mask +beside_edge +beside_whole) (bit-mask +beside_edge +beside_whole)))
		((list +beside_word +beside_word))))

(defun assert-holds? (elem before after)
	; (assert-holds? elem before after) -> :t | :nil
	;a group's edge always
	(bind '(kind a edge &ignore) elem)
	(cond
		((= kind +rx_bol) (bits? before (first (assert-asks elem))))
		((= kind +rx_eol) (bits? after (second (assert-asks elem))))
		((/= kind +rx_word))
		((= edge +rx_edge_whole) (bits? (logior before after) (first (assert-asks elem))))
		((= edge +rx_edge_is) (/= (logand before +beside_word) (logand after +beside_word)))
		((= (logand before +beside_word) (logand after +beside_word)))))

(defun ways-on (froms before after)
	; (ways-on froms before after) -> (hit tests)
	;the tests reached from some elements with no character taken, in the
	;order they are to be tried, none behind the end of the program, a hit
	(defq todo (reverse froms) seen (list) tests (list) hit :nil)
	(while (and (not hit) (defq at (pop todo)))
		(cond
			((= at size) (setq hit :t))
			((find at seen))
			(:t (push seen at)
				(defq elem (elem-get elems at))
				(bind '(kind count one two) elem)
				(cond
					((<= kind +rx_any) (push tests at))
					((= kind +rx_split)
						;of two ways the second is tried first
						(push todo (+ at one))
						(if (= count 2) (push todo (+ at two))))
					((assert-holds? elem before after) (push todo (inc at)))))))
	(list hit tests))

(defun ways-back (froms after before)
	; (ways-back froms after before) -> (hit tests)
	;the tests that some elements are reached from with no character taken
	;between, a hit if the start of the program is one
	(defq todo (cat froms) seen (list) tests (list) hit :nil)
	(while (defq at (pop todo))
		(unless (find at seen)
			(push seen at)
			(if (= at 0) (setq hit :t))
			(each (lambda (from)
					(defq elem (elem-get elems from) kind (first elem))
					(cond
						((<= kind +rx_any) (push tests from))
						((or (= kind +rx_split) (assert-holds? elem before after)) (push todo from))))
				(elem-get backs at))))
	(list hit (sort tests (const -))))

(defun state-of (froms beside)
	; (state-of froms beside) -> index
	;the state of these elements and what is beside the place, a new one if
	;it is not known, none of no element
	(if (empty? froms) +state_none
		(defq key (str froms beside) at (. known :find key))
		(unless at
			(. known :insert key (setq at (length states)))
			(push states (list froms beside)))
		at))

(defun rows-joined (rows order)
	; (rows-joined rows order) -> ((last target hit) ...)
	;a row for each kind of character, by its number of the order, those side
	;by side that are alike one, by the last of them; the last kind, the 0,
	;by itself
	(defq out (list) end_kind (dec (length order)))
	(each (lambda (kind)
			(bind '(target hit) (elem-get rows kind))
			(defq row (last out))
			(if (and row (< (!) end_kind) (= (second row) target) (eql (third row) hit))
				(elem-set row 0 (!))
				(push out (list (!) target hit)))) order)
	out)

(defun machine-joined (states order)
	; (machine-joined machine order) -> machine
	(bind '(edge starts states) states)
	(list edge (rows-joined starts order)
		(map (lambda ((at_edge rows)) (list at_edge (rows-joined rows order))) states)))

(defun machine-rows (states)
	; (machine-rows machine) -> num
	(reduce (lambda (sum (& rows)) (+ sum (length rows))) (third states) (length (second states))))

(defun kinds-order (ahead letter)
	; (kinds-order machine letter) -> (kind ...)
	;the order the kinds are best numbered in: those that leave a search
	;where it is, no match begun, then by the state each goes to, and the 0
	;last, so where most of a text is passed over one compare tells
	(bind '(& starts states) ahead)
	(defq hunt (first (elem-get starts letter)) order (map! (const !) '() 1 (length starts)))
	(when (/= hunt +state_none)
		(defq rows (second (elem-get states hunt))
			to-of (# (if (= (defq to (first (elem-get rows %0))) hunt) (dec +state_none) to)))
		(sort order (lambda (a b) (if (= (defq by (- (to-of a) (to-of b))) 0) (- a b) by))))
	(push order 0))

(defun machine (ways start keeps asks on)
	; (machine ways start keeps asks on) -> :nil | (edge starts states)
	;starts and each state's rows are of a (target hit) for each kind
	;every state from a start element on. ways finds the tests from one, on
	;is how far past a test that passes is, keeps and asks what an assert
	;asks of the character passed and the next. A state is what is so at the
	;edge of the text, :t a hit, then its rows; edge and starts the state to
	;begin in, at an edge or by the character passed
	(defq known (Fmap 101) states (list) done (list) forward (= on 1)
		edge (state-of (list start) (logand +beside_edge keeps))
		starts (map (# (list (state-of (list start) (logand %0 keeps)) :nil)) besides))
	(while (and (< (length done) (length states)) (<= (length states) +states_most))
		(bind '(froms beside) (elem-get states (length done)))
		;the ways on for each thing the next character may be beside a place
		(defq found (list) hunts (and forward (= (last froms) start))
			ways-for (lambda (next)
				(ifn (some (# (if (= (first %0) next) (second %0))) found)
					(second (last (push found (list next (ways froms beside next))))))))
		(defq at_edge (first (ways-for (logand +beside_edge asks))))
		(push done (list at_edge (map (lambda (next)
				(bind '(hit tests) (ways-for (logand next asks)))
				(defq k (!) to (reduce (# (if (elem-get (elem-get passes %1) k) (push %0 (+ %1 on)) %0)) tests (list)))
				;no match yet, so one may begin at the next place, behind the rest
				(and hunts (not hit) (push to start))
				(list (state-of to (logand next keeps)) hit)) besides))))
	(when (<= (length states) +states_most)
		;a state no hit can come of is as none
		(defq live (map (lambda ((at_edge rows)) (or at_edge (some (const second) rows))) done) more :t)
		(while more
			(setq more :nil)
			(each (lambda ((& rows) alive)
					(and (not alive)
						(some (lambda ((to &ignore)) (and (/= to +state_none) (elem-get live to))) rows)
						(elem-set live (!) (setq more :t)))) done live))
		(defq to-live (lambda ((to hit)) (list (if (and (/= to +state_none) (elem-get live to)) to +state_none) hit)))
		(list (first (to-live (list edge :nil))) (map to-live starts)
			(map (lambda ((at_edge rows)) (list at_edge (map to-live rows))) done))))

(defun regexp-states (prog classes)
	; (regexp-states prog classes) -> :nil | (kinds forward back)
	;the machines of a program, :nil if there are too many states
	(defq elems (partition prog +rx_elem_size) size (length elems) asked (map (const assert-asks) elems)
		before (reduce (# (logior %0 (first %1))) asked 0) after (reduce (# (logior %0 (second %1))) asked 0))
	(bind '(kinds firsts) (char-kinds (if (bits? (logior before after) +beside_line)
		(cat classes (list +char_class_lf)) classes)))
	(defq besides (map (const char-beside) firsts)
		has (map (lambda (cls) (map (# (if (find (char %0) cls) :t :nil)) firsts)) classes)
		passes (map (lambda ((kind a &ignore))
			(cond
				((= kind +rx_in) (elem-get has a))
				((= kind +rx_out) (map (# (not %0)) (elem-get has a)))
				((= kind +rx_any) (map (lambda (&ignore) :t) firsts)))) elems)
		;the elements each is reached from
		backs (map! (const list) '() 0 (inc size)))
	(each (lambda ((kind count one two))
			(cond
				((= kind +rx_split)
					(push (elem-get backs (+ (!) one)) (!))
					(if (= count 2) (push (elem-get backs (+ (!) two)) (!))))
				((push (elem-get backs (inc (!))) (!))))) elems)
	(when (defq ahead (machine (const ways-on) 0 before after 1))
		(when (defq behind (machine (const ways-back) size after before 0))
			(defq order (kinds-order ahead (elem-get kinds (ascii-code "e")))
				numbers (map (# (find %0 order)) (map! (const !) '() 0 (length order))))
			(setq ahead (machine-joined ahead order) behind (machine-joined behind order))
			(if (<= (+ (machine-rows ahead) (machine-rows behind)) +rows_most)
				(list (map (# (elem-get numbers %0)) kinds) ahead behind)))))

;module
(export-symbols '(regexp-states))
(env-pop)
