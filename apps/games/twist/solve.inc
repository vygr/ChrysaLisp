;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Twist, its solver: the turns that solve a puzzle from where it is, which it
; works out from that alone and not from how it came to be so.
;
; What is asked of a puzzle on the way is a few facts, (fact-made), each marks
; put on some of its places or of its sides, which a turn only puts in another
; order. All the ways a fact can be are come to from how it is when solved, and a
; table made of which each turn makes of each. The search, ./lisp.vp, goes by those
; tables, and by one of how far off being solved each two facts are together.
;
; A cube of three is solved in two parts, H. Kociemba's way: first by any turn,
; till each corner and edge faces as it may and the edges of the middle layer are
; in it, then by the turns alone that leave that so. The first way found is short,
; and while there is time shorter ones are looked for, by longer first parts. One
; of two is a few million positions, all of them in one table, so the way is as
; short as there is.
;
; It is solved however it is held: what is looked at is the puzzle turned to where
; its middles, or one of its corners, are at home, and the way that is found is
; turned back.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "class/buf/lisp.inc")
(import "./kinds.inc")
(import "./solve_names.inc")

;module
(env-push)

(ffi (cat (path-to-file) "solve") find-do)
; (find-do find do mem) -> num

;a fact of a puzzle: its places, ((place way) ...), way :nil for all of a place; what a mark on each is worth, so that
;all of them together are one num; the num of every way it can be, by its number; and what each turn makes of each, way
;after way
(enums +fact 0
	(enum places worths keys table))

;one part of a search: its turns, the three facts it goes by, the search, and its memory
(enums +part 0
	(enum turns facts find mem))

(defq
	;how long shorter ways are looked for, and how many places are looked at before the rest of the node has its turn,
	;and at the most for a second part once there is a way
	+solve_time 1200000 +solve_looks 200000 +solve_second 400000
	;the longest a first and a second part ever are
	+solve_first_most 12 +solve_second_most 18
	;the solvers made already, by kind
	*solvers* (Fmap 7))

(defun turning-back (which)
	; (turning-back num) -> num
	;the one of *turnings* that undoes another
	(some (# (if (= (turning-then which %0) 0) %0)) (map! (const !) '() 0 +turnings)))

(defun fact-made (places marks turns all_turns)
	; (fact-made ((place way) ...) nums (turn ...) (turn ...)) -> fact
	;by the turns that may be made, by their numbers
	(defq orders (map (lambda (at)
			;where what is at each place after a turn was before it
			(defq turn (elem-get all_turns at) back (turning-back (elem-get turn +turn_by)))
			(reduce (lambda (out (place way))
					(defq from (!))
					(when (<= (elem-get turn +turn_low) (nums-dot (elem-get turn +turn_way) place) (elem-get turn +turn_high))
						(defq m (elem-get *turnings* back) was (str (list (turned m place) (if way (turned m way)))) from (some (# (if (eql (str %0) was) (!))) places)))
					(push out from (inc from) 0 0))
				places (nums)))
			turns)
		base (inc (reduce (const max) marks 0)) worth 1 worths (reduce (lambda (out &ignore) (push out worth) (setq worth (* worth base)) out) marks (nums))
		;a map goes by the one num of them, as the nums themselves would all be in the one bucket of it
		numbers (Fmap 16384) ways (list marks) keys (nums (nums-dot marks worths)) table (nums) none (nums) at 0)
	(. numbers :insert (first keys) 0)
	(while (< at (length ways))
		(defq way (elem-get ways at))
		(each (lambda (order)
				(defq to (splice way none order) key (nums-dot to worths) number (. numbers :find key))
				(unless number
					(. numbers :insert key (setq number (length ways)))
					(push ways to)
					(push keys key))
				(push table number))
			orders)
		(if (= (logand (++ at) 0x3ff) 0) (task-slice)))
	(list places worths keys table))

(defun fact-now (fact pieces position marked)
	; (fact-now fact (piece ...) nums (lambda (piece num)) -> ((place way mark) ...)) -> num
	;which of its ways a fact is now, by what of each piece is marked and where that is
	(defq marks (reduce (lambda (out &ignore) (push out 0)) (first fact) (nums)) names (map (const str) (first fact)))
	(each (lambda (piece which)
			(defq m (elem-get *turnings* which) at (!))
			(each (lambda ((way mark))
					(elem-set marks (find (str (list (turned m (first piece)) (if way (turned m way)))) names) mark))
				(marked piece at)))
		pieces position)
	(find (nums-dot marks (elem-get fact +fact_worths)) (elem-get fact +fact_keys)))

(defun part-made (turns all_turns facts)
	; (part-made (turn ...) (turn ...) (first second shared)) -> part
	;its tables in memory, and how far off each two of its facts are filled in
	(defq count (length turns) sizes (map (# (/ (length (elem-get %0 +fact_table)) count)) facts) shareds (last sizes)
		ats (list 0) bytes (map (# (align %0 +long_size)) (cat (map (# (* %0 count +int_size)) sizes) (list (* (first sizes) shareds) (* (second sizes) shareds)))))
	(each (# (push ats (+ (last ats) %0))) bytes)
	(defq mem (buf (last ats)) find (str-alloc +find_size))
	(unless mem (throw "No memory to solve with !" count))
	(each (lambda (fact at size) (buf-set mem at (* (length (defq table (nums-convert (elem-get fact +fact_table) (ints)))) +int_size) table)) facts ats bytes)
	(setf-> find (+find_turns count) (+find_shareds shareds) (+find_first_at (first ats)) (+find_second_at (second ats)) (+find_shared_at (third ats))
		(+find_first_off (elem-get ats 3)) (+find_second_off (elem-get ats 4)))
	;after a turn comes none of its own layer, and of two across from each other, that are the same either way, the one
	;that is first
	(defq layer (# (slice (elem-get all_turns %0) +turn_way +turn_by)) axis (# (elem-get (elem-get all_turns %0) +turn_axis)))
	(times (inc count)
		(defq last_one (if (< (!) count) (elem-get turns (!))) may 0)
		(each (lambda (turn)
				(unless (and last_one (= (axis turn) (axis last_one)) (or (= (/ turn 3) (/ last_one 3)) (< turn last_one)))
					(setq may (+ may (<< 1 (!)))))) turns)
		(set-long find (+ +find_after (* (if last_one (!) +find_turns_most) +long_size)) may))
	(each (lambda (of at size many)
			(buf-set mem at size (fill (nums) (/ size +long_size) -1))
			(buf-set mem at 1 (char 0))
			(setf-> find (+find_fill_of of) (+find_fill_at at) (+find_fill_count many) (+find_fill_far 0))
			(while (> (find-do find +find_do_fill mem) 0)
				(setf find +find_fill_far (inc (getf find +find_fill_far)))
				(task-slice)))
		(slice ats 0 2) (slice ats 3 5) (slice bytes 3 5) sizes)
	(list turns facts find mem))

(defun part-off (part places)
	; (part-off part (first second shared)) -> num
	;how far off being done it is, at the least
	(bind '(first_one second_one shared) places)
	(enum-bind +part part find mem)
	(defq count (getf find +find_shareds))
	(max (buf-get mem (+ (getf find +find_first_off) (* first_one count) shared) +type_ubyte)
		(buf-get mem (+ (getf find +find_second_off) (* second_one count) shared) +type_ubyte)))

(defun part-begin (part places long_as)
	; (part-begin part (first second shared) num)
	;a search of that many turns set at its start
	(bind '(first_one second_one shared) places)
	(defq find (elem-get part +part_find))
	(setf-> find (+find_long_as long_as) (+find_level 0))
	(each (# (set-long find (+ +find_levels %0) %1)) (list +find_level_first +find_level_second +find_level_shared +find_level_turn) (list first_one second_one shared 0)))

(defun part-next (part &optional most)
	; (part-next part [num]) -> :nil | (turn ...)
	;the next way of that many turns, if there is one, or so many places were looked at and it was not found
	(enum-bind +part part turns find mem)
	(defq said +found_more looked 0)
	(while (and (= said +found_more) (or (not most) (< looked most)))
		(setf find +find_looks +solve_looks)
		(setq said (find-do find +find_do_search mem) looked (+ looked +solve_looks))
		(task-slice))
	(if (= said +found_way)
		(map! (# (elem-get turns (dec (get-long find (+ +find_levels (* (!) +find_level_size) +find_level_turn))))) '() 0 (getf find +find_long_as))))

(defun turns-joined (way)
	; (turns-joined (turn ...)) -> (turn ...)
	;two of the one layer made one or none, those of the layer across from it between them or not
	(reduce (lambda (out turn)
			(defq quarters (# (elem-get '(1 3 2) (% %0 3))) at (some! (# (if (= (/ %0 3) (/ turn 3)) (!))) (list out) :nil (length out) (max 0 (- (length out) 2))))
			(cond
				((and at (or (= at (dec (length out))) (= (logxor (/ (last out) 3) 1) (/ turn 3))))
					(defq many (logand (+ (quarters (elem-get out at)) (quarters turn)) 3) out (cat (slice out 0 at) (slice out (inc at) -1)))
					(if (= many 0) out (push out (+ (* (/ turn 3) 3) (elem-get '(0 0 2 1) many)))))
				((push out turn))))
		way (list)))

(defun solve-places (pieces many sides)
	; (solve-places (piece ...) num :t|:nil) -> ((place way) ...)
	;the homes of those pieces that have so many stickers, or each side of each
	(reduce (lambda (out (home stickers))
			(if (= (length stickers) many)
				(if sides (each (# (push out (list home (first %0)))) stickers) (push out (list home :nil))))
			out) pieces (list)))

(defun sticker-of (piece colours)
	; (sticker-of piece (colour ...)) -> :nil | way
	(some (# (if (find (second %0) colours) (first %0))) (second piece)))

;what each fact marks of a piece: which corner it is; its side that is up or down when solved; an edge's the same, or
;of one of the middle layer that which is front or back; is it an edge of the middle layer; and which of those it is,
;and which of the others
(defun no-marks (piece at) '())
(defun corner-marks (piece at) (if (= (length (second piece)) 3) (list (list :nil (inc at))) '()))
(defun corner-side-marks (piece at) (if (= (length (second piece)) 3) (list (list (sticker-of piece (list +face_up +face_down)) 1)) '()))
(defun edge-side-marks (piece at)
	(if (= (length (second piece)) 2) (list (list (or (sticker-of piece (list +face_up +face_down)) (sticker-of piece (list +face_front +face_back))) 1)) '()))
(defun middle? (piece) (and (= (length (second piece)) 2) (not (sticker-of piece (list +face_up +face_down)))))
(defun middle-marks (piece at) (if (middle? piece) '((:nil 1)) '()))
(defun middle-edge-marks (piece at) (if (middle? piece) (list (list :nil (inc at))) '()))
(defun layer-marks (piece at) (if (and (= (length (second piece)) 2) (not (middle? piece))) (list (list :nil (inc at))) '()))

(defun solver-made (kind)
	; (solver-made kind) -> (part ...)
	(bind '(pieces turns) (twist-made kind))
	(defq side (elem-get (elem-get *twist_kinds* kind) +kind_side) outer (filter (# (= (elem-get (elem-get turns %0) +turn_low) (dec side))) (map! (const !) '() 0 (length turns)))
		fact (lambda (many sides marked by)
			(defq places (solve-places pieces many sides) blank (list places :nil (Fmap 1) :nil) marks (nums) names (map (const str) places))
			(each (lambda (&ignore) (push marks 0)) places)
			(each (lambda (piece) (each (lambda ((way mark)) (elem-set marks (find (str (list (first piece) way)) names) mark)) (marked piece (!)))) pieces)
			(push (fact-made places marks by turns) marked)))
	(if (= side 2)
		(progn
			(defq by (filter (# (find (/ %0 3) (list +face_up +face_right +face_front))) outer))
			(list (part-made by turns (list (fact 3 :nil (const corner-marks) by) (fact 3 :nil (const no-marks) by) (fact 3 :t (const corner-side-marks) by)))))
		(defq by (filter (# (or (< (/ %0 3) +face_front) (= (% %0 3) 2))) outer))
			(list (part-made outer turns (list (fact 3 :t (const corner-side-marks) outer) (fact 2 :t (const edge-side-marks) outer) (fact 2 :nil (const middle-marks) outer)))
				(part-made by turns (list (fact 3 :nil (const corner-marks) by) (fact 2 :nil (const layer-marks) by) (fact 2 :nil (const middle-edge-marks) by))))))

(defun part-places (part pieces position)
	; (part-places part (piece ...) nums) -> (num num num)
	(map (# (fact-now %0 pieces position (last %0))) (elem-get part +part_facts)))

(defun solve-held (pieces position)
	; (solve-held (piece ...) nums) -> turning
	;how the whole of it is turned: by where its up and front middles face, or by its corner that is down, back and left
	(defq way_of (lambda (colour) (some (lambda ((& stickers) which) (and (= (length stickers) 1) (= (second (first stickers)) colour) (turned (elem-get *turnings* which) (first (first stickers))))) pieces position))
		up (way_of +face_up))
	(if up
		(progn
			(defq front (way_of +face_front))
			(some (# (and (eql (turned %0 (elem-get *face_ways* +face_up)) up) (eql (turned %0 (elem-get *face_ways* +face_front)) front) (!))) *turnings*))
		(some (lambda ((& stickers) which) (if (every (# (find (second %0) (list +face_down +face_back +face_left))) stickers) which)) pieces position)))

(defun solve-first (part pieces position)
	; (solve-first part (piece ...) nums) -> (turn ...)
	;the shortest way of one part alone
	(defq places (part-places part pieces position) far (part-off part places) way (if (= far 0) '()))
	(until way
		(part-begin part places far)
		(setq way (part-next part))
		(++ far))
	way)

(defun solve-two (first_part second_part pieces turns position looked_for)
	; (solve-two part part (piece ...) (turn ...) nums us) -> (turn ...)
	;the shortest there is time for of both parts
	(defq places (part-places first_part pieces position) far (part-off first_part places) best :nil till (+ (pii-time) looked_for)
		try (lambda (way)
			;the second part after one first, if it makes it shorter
			(defq then (reduce (# (twist-turned pieces (elem-get turns %1) %0)) way position) at (part-places second_part pieces then) long_as (part-off second_part at) found :nil)
			(if (= long_as 0) (setq found '()))
			(while (and (not found) (<= long_as (if best (min +solve_second_most (- (length best) (length way) 1)) +solve_second_most)))
				(part-begin second_part at long_as)
				(setq found (part-next second_part (if best +solve_second)))
				(++ long_as))
			(and found (or (not best) (< (length (defq all (turns-joined (cat way found)))) (length best))) (setq best (turns-joined (cat way found))))))
	(when (= far 0) (try '()) (setq far 1))
	(while (and (<= far +solve_first_most) (or (not best) (and (< far (length best)) (< (pii-time) till))))
		(part-begin first_part places far)
		(while (and (or (not best) (< (pii-time) till)) (defq way (part-next first_part))) (try way))
		(++ far))
	best)

(defun twist-solve (kind position &optional looked_for)
	; (twist-solve kind (turning ...) [us]) -> (turn ...)
	;the turns that solve it from there, a shorter way than the first looked for that long
	(bind '(pieces turns) (twist-made kind))
	(defq parts (or (. *solvers* :find kind) (progn (. *solvers* :insert kind (defq made (solver-made kind))) made))
		held (solve-held pieces position) back (turning-back held) home (reduce (# (push %0 (turning-then %1 back))) position (nums))
		way (if (> (length parts) 1) (solve-two (first parts) (second parts) pieces turns home (ifn looked_for +solve_time)) (solve-first (first parts) pieces home)))
	;each turn as it is of the puzzle as it is held
	(map (lambda (at)
			(defq turn (elem-get turns at) out (turned (elem-get *turnings* held) (elem-get turn +turn_way)) kind_of (% at 3))
			(some (lambda ((& way low &ignore)) (and (= (% (!) 3) kind_of) (= low (elem-get turn +turn_low)) (eql way out) (!))) turns))
		way))

;module
(export-symbols '(*solvers* twist-solve solver-made))
(env-pop)
