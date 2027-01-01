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
; short as there is. So are a skewb and a pyraminx, which have fewer.
;
; It is solved however it is held: what is looked at is the puzzle turned to where
; its middles, or one of its corners, are at home, and the way that is found is
; turned back.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "class/buf/lisp.inc")
(import "./kinds.inc")
(import "./solve_names.inc")
(import "./facts.inc")
(import "./big.inc")

;module
(env-push)

(ffi (cat (path-to-file) "solve") find-do)
; (find-do find do mem) -> num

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
	(defq layer (# (elem-get (elem-get all_turns %0) +turn_layer)) axis (# (elem-get (elem-get all_turns %0) +turn_axis)))
	(times (inc count)
		(defq last_one (if (< (!) count) (elem-get turns (!))) may 0)
		(each (lambda (turn)
				(unless (and last_one (= (axis turn) (axis last_one)) (or (= (layer turn) (layer last_one)) (< turn last_one)))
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

;a pyraminx's corners stand still to each other as the two layers of each are turned, and so do four of a skewb's, *skewb_held*,
;turned by those alone. What is marked is which way round each of them is, by one side; and which of the others is where,
;and which way round
(defun frame? (piece)
	(and (= (length (second piece)) 3) (if (= puzzle +puzzle_pyraminx) (find (first piece) *pyraminx_ways*) (some (# (eql (elem-get *skewb_ways* %0) (first piece))) *skewb_held*))))
(defun frame-marks (piece at) (if (frame? piece) (list (list (first (first (second piece))) 1)) '()))
(defun skewb-corner-marks (piece at) (if (= (length (second piece)) 3) (list (list (first (first (second piece))) (if (frame? piece) 1 (+ 2 (/ at 2))))) '()))
(defun skewb-middle-marks (piece at) (if (= (length (second piece)) 1) (list (list :nil (second (first (second piece))))) '()))
(defun pyraminx-edge-marks (piece at) (if (= (length (second piece)) 2) (list (list (first (first (second piece))) (- at 7))) '()))

(defun solver-made (kind)
	; (solver-made kind) -> (part ...)
	(bind '(pieces turns) (twist-made kind))
	(defq side (elem-get (elem-get *twist_kinds* kind) +kind_side) puzzle (twist-puzzle kind) outer (filter (# (= (elem-get (elem-get turns %0) +turn_low) (dec side))) (map! (const !) '() 0 (length turns)))
		fact (lambda (many sides marked by)
			(defq places (solve-places pieces many sides) blank (list places :nil (Fmap 1) :nil) marks (nums) names (map (const str) places))
			(each (lambda (&ignore) (push marks 0)) places)
			(each (lambda (piece) (each (lambda ((way mark)) (elem-set marks (find (str (list (first piece) way)) names) mark)) (marked piece (!)))) pieces)
			(push (fact-made places marks by turns) marked)))
	(cond
		((/= puzzle +puzzle_cube)
			;every way there is of both facts together is in the one table
			(defq skewb (= puzzle +puzzle_skewb) by (filter (lambda (at)
				(enum-bind +turn (elem-get turns at) way low)
				(if skewb (some (# (eql (elem-get *skewb_ways* %0) way)) *skewb_held*) (= low 2))) (map! (const !) '() 0 (length turns))))
			(list (part-made by turns (if skewb
				(list (fact 1 :nil (const skewb-middle-marks) by) (fact 1 :nil (const no-marks) by) (fact 3 :t (const skewb-corner-marks) by))
				(list (fact 2 :t (const pyraminx-edge-marks) by) (fact 2 :nil (const no-marks) by) (fact 3 :t (const frame-marks) by))))))
		((= side 2)
			(defq by (filter (# (find (turn-layer %0) (list +face_up +face_right +face_front))) outer))
			(list (part-made by turns (list (fact 3 :nil (const corner-marks) by) (fact 3 :nil (const no-marks) by) (fact 3 :t (const corner-side-marks) by)))))
		(:t (defq by (filter (# (or (< (turn-layer %0) +face_front) (turn-half? %0))) outer))
			(list (part-made outer turns (list (fact 3 :t (const corner-side-marks) outer) (fact 2 :t (const edge-side-marks) outer) (fact 2 :nil (const middle-marks) outer)))
				(part-made by turns (list (fact 3 :nil (const corner-marks) by) (fact 2 :nil (const layer-marks) by) (fact 2 :nil (const middle-edge-marks) by)))))))

(defun part-places (part pieces position)
	; (part-places part (piece ...) nums) -> (num num num)
	(map (# (fact-now %0 pieces position (last %0))) (elem-get part +part_facts)))

(defun solve-held (pieces position)
	; (solve-held (piece ...) nums) -> turning
	;how the whole of it is turned: by where its up and front middles face, or by its corner that is down, back and left
	(defq way_of (lambda (colour) (some (lambda ((home stickers) which) (and (= (length stickers) 1) (= (second (first stickers)) colour) (= (length (filter (# (= %0 0)) home)) 2) (turned (elem-get *turnings* which) (first (first stickers))))) pieces position))
		up (way_of +face_up))
	(if up
		(progn
			(defq front (way_of +face_front))
			(some (# (and (eql (turned %0 (elem-get *face_ways* +face_up)) up) (eql (turned %0 (elem-get *face_ways* +face_front)) front) (!))) *turnings*))
		(some (lambda ((& stickers) which) (if (every (# (find (second %0) (list +face_down +face_back +face_left))) stickers) which)) pieces position)))

(defun frame-held (pieces position puzzle)
	; (frame-held (piece ...) nums +puzzle) -> turning
	;how the whole of a pyraminx or a skewb is turned, by where those that stand still to each other are
	(defq frame (reduce! (lambda (out piece which) (if (frame? piece) (push out (list (first piece) (turned (elem-get *turnings* which) (first piece)))) out)) (list pieces position) (list)))
	(some (lambda (m) (and (every (lambda ((home now)) (eql (turned m home) now)) frame) (!))) *turnings*))

(defun solve-corners (pieces turns position)
	; (solve-corners (piece ...) (turn ...) nums) -> (turn ...)
	;the corners alone of a pyraminx, each turned till it is as what is behind it is
	(reduce (lambda (out way)
			(defq at (lambda (home) (some (# (if (eql (first %0) home) %1)) pieces position)) corner (at (nums-scale way 2)) behind (at way))
			(if (= corner behind) out
				(push out (some (# (and (eql (elem-get %0 +turn_way) way) (= (elem-get %0 +turn_low) 6) (= (turning-then corner (elem-get %0 +turn_by)) behind) (!))) turns))))
		*pyraminx_ways* (list)))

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
			(and found (< (length (defq all (turns-joined (cat way found) turns))) (if best (length best) (inc (length all)))) (setq best all))))
	(when (= far 0) (try '()) (setq far 1))
	(while (and (<= far +solve_first_most) (or (not best) (and (< far (length best)) (< (pii-time) till))))
		(part-begin first_part places far)
		(while (and (or (not best) (< (pii-time) till)) (defq way (part-next first_part))) (try way))
		(++ far))
	best)

(defun solver-of (kind)
	; (solver-of kind) -> (part ...)
	;made the once
	(or (. *solvers* :find kind) (progn (. *solvers* :insert kind (defq made (solver-made kind))) made)))

(defun solve-big (pieces turns position looked_for)
	; (solve-big (piece ...) (turn ...) nums us) -> :nil | (turn ...)
	;a cube of four or five made one of three, and that solved
	(bind '(three three_turns) (twist-made +kind_first))
	(when (defq got (big-reduced pieces turns three position))
		(bind '(way after) got)
		(defq parts (solver-of +kind_first) then (solve-two (first parts) (second parts) three three_turns (as-three pieces after three) looked_for))
		(turns-joined (cat way (map (lambda (at) (defq text (first (elem-get three_turns at))) (some (# (if (eql (first %0) text) (!))) turns)) then)) turns)))

(defun twist-solve (kind position &optional looked_for)
	; (twist-solve kind (turning ...) [us]) -> :nil | (turn ...)
	;the turns that solve it from there, a shorter way than the first looked for that long
	(bind '(pieces turns) (twist-made kind))
	(defq looked_for (ifn looked_for +solve_time) puzzle (twist-puzzle kind) cube (= puzzle +puzzle_cube) held (if cube (solve-held pieces position) (frame-held pieces position puzzle)) back (turning-back held)
		home (reduce (# (push %0 (turning-then %1 back))) position (nums)) side (elem-get (elem-get *twist_kinds* kind) +kind_side)
		way (cond
			((not cube)
				(defq way (solve-first (first (solver-of kind)) pieces home))
				(if (= puzzle +puzzle_pyraminx) (cat way (solve-corners pieces turns (reduce (# (twist-turned pieces (elem-get turns %1) %0)) way home))) way))
			((= side 2) (solve-first (first (solver-of kind)) pieces home))
			((= side 3) (bind '(first_part second_part) (solver-of kind)) (solve-two first_part second_part pieces turns home looked_for))
			((solve-big pieces turns home looked_for))))
	;each turn as it is of the puzzle as it is held
	(if way (map (# (turn-held turns %0 held)) way)))

;module
(export-symbols '(*solvers* twist-solve solver-made solver-of solve-held))
(env-pop)
