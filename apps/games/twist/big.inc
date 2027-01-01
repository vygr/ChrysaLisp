;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Twist, the solver of a cube of four or five, as far as where it is one of three:
; the four, or eight and the middle, of each side all of its colour, and the two,
; or three, of each edge by each other. ./solve.inc does the rest.
;
; There is no table of so much. So it is gone through by a wide search, the
; native (sift-do) of ./lisp.vp: of all that the turns make of some thousands of
; positions the best are kept, by how far off each of a few facts of them is. First
; the sides, by any turns of a layer but the middle one. Then the edges, by turns
; of the faces, which leave the sides as they are, and by a few turns in a row
; that do so together, (big-runs): an inner layer, some of the faces, and that
; layer back.
;
; An inner layer turned once puts the edge pieces in an odd order, and turns of
; the faces never do. Left so there would be one edge that can not be put
; right, so how odd they are is a fact of the sides' search, and there never is.
;
; Facts alike but for how the cube is held go by one table: each is asked of the
; cube as it would be turned to where the one of the table is.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "class/buf/lisp.inc")
(import "./kinds.inc")
(import "./solve_names.inc")
(import "./facts.inc")

;module
(env-push)

(ffi (cat (path-to-file) "sift") sift-do)
; (sift-do sift do mem) -> num

;a wide search made ready: itself, its memory, where its levels begin and how many it has room for, how many positions are
;kept of each, and how far off each way of each fact is
(enums +wide 0
	(enum sift mem levels_at levels most fars))

(defq
	;how many positions are kept of a level for some sides at once, for one and for the edges, and how many levels there may be
	+sides_most 20000 +side_most 4000 +edges_most 3000 +levels_most 48
	;how many times a level is gone over at the most, as some positions are come to more than one way and leave room
	+sift_again 4
	;how much an edge not put by its own counts, in turns
	+edge_far 4
	;the turns that put two that are for an edge the other way up, as the faces between an inner layer and that back
	+edge_flips ''("R F' U R' F" "L' F U' L F'" "F' L F' L' U'" "F R U R' F'")
	;two edges across from each other put one for the other, which the faces alone can not do, as a cube of four may end
	+edge_swap "2R2 U2 2R2 U2 2U2 2R2 2U2")

(defun home-kind (home)
	; (home-kind place) -> str
	;which pieces it may be put among by turns, the same for all of those
	(str (sort (map (const abs) home) (const -))))

(defun turn-back (turn)
	; (turn-back num) -> num
	;the one that undoes it: of the three of a layer, one after the other, the first and second do each other
	(+ (* (/ turn 3) 3) (elem-get '(1 0 2) (% turn 3))))

(defun turn-held (turns at by)
	; (turn-held (turn ...) num turning) -> num
	;which turn one is, of the cube turned so. A middle layer is there by the one way along its axis, so by the other it
	;is that turned back
	(defq turn (elem-get turns at) low (elem-get turn +turn_low) way (turned (elem-get *turnings* by) (elem-get turn +turn_way))
		found (# (defq way_of %0 kind %1) (some (# (and (= (% (!) 3) kind) (= (elem-get %0 +turn_low) low) (eql (elem-get %0 +turn_way) way_of) (!))) turns)))
	(or (found way (% at 3)) (found (nums-scale way -1) (% (turn-back at) 3))))

(defun named-turn (turns text)
	; (named-turn (turn ...) str) -> num
	(some (# (if (eql (first %0) text) (!))) turns))

(defun ways-off (table costs ends)
	; (ways-off nums (cost ...) (way ...)) -> nums
	;what it costs at the least from each way of a fact to the nearest of some of them, by its table of moves that cost so
	;much, each of which another undoes for as much; -1 if there is none
	(defq count (length costs) off (fill (nums) (/ (length table) count) -1) far 0 todo (list (cat ends)))
	(while (< far (length todo))
		(each (lambda (way)
				(when (= (elem-get off way) -1)
					(elem-set off way far)
					(defq at (* way count))
					(each! (lambda (to)
							(when (= (elem-get off to) -1)
								(defq then (+ far (elem-get costs (- (!) at))))
								(while (<= (length todo) then) (push todo (list)))
								(push (elem-get todo then) to)))
						(list table) at (+ at count))))
			(elem-get todo far))
		(++ far)
		(task-slice))
	off)

(defun runs-table (table count runs)
	; (runs-table nums num ((column ...) ...)) -> nums
	;a table of so many turns made one of runs of them, a column each
	(defq ways (/ (length table) count) columns (map! (lambda () (defq at (!)) (map! (# (elem-get table (+ (* (!) count) at))) '() 0 ways)) '() 0 count)
		made (map (lambda (run) (reduce! (lambda (out column) (defq by (elem-get columns column)) (map (# (elem-get by %0)) out)) (list run) (elem-get columns (first run)) 1)) runs) out (nums))
	(times ways (defq way (!)) (each (# (push out (elem-get %0 way))) made))
	out)

(defun wide-made (tables facts costs most)
	; (wide-made ((table far) ...) ((num columns) ...) (cost ...) num) -> wide
	;of facts that go by so many tables, each by the number of its own and which column of that each turn is
	(defq turns (length costs) set_size (* most 4) sift (str-alloc +sift_size) ats (list 0)
		parts (cat (reduce (lambda (out (table far)) (push out (nums-convert table (shorts)) (nums-convert (apply (const nums) far) (bytes)))) tables (list))
			(map (# (nums-convert (second %0) (shorts))) facts) (list (nums-convert (apply (const nums) costs) (bytes))))
		sizes (map (# (* (length %0) (if (eql (last (type-of %0)) :bytes) 1 +short_size))) parts))
	;a set of a size that is a power of two
	(defq wide 1) (while (< wide set_size) (setq wide (* wide 2)))
	(each (# (push ats (align (+ (last ats) %0) +long_size))) sizes)
	(defq set_at (last ats) levels_at (align (+ set_at (* wide +int_size)) +long_size) mem (buf (+ levels_at (* +levels_most most +sift_at_size))))
	(unless mem (throw "No memory to solve with !" most))
	(each (lambda (part at size) (buf-set mem at size part)) parts ats sizes)
	(setf-> sift (+sift_facts (length facts)) (+sift_turns turns) (+sift_costs_at (elem-get ats (dec (length parts)))) (+sift_to_most most)
		(+sift_set_at set_at) (+sift_set_mask (dec wide)))
	(each (lambda ((which &ignore))
			(defq at (+ +sift_fact (* (!) +sift_fact_size)))
			(set-long sift (+ at +sift_fact_table) (elem-get ats (* 2 which)))
			(set-long sift (+ at +sift_fact_far) (elem-get ats (inc (* 2 which))))
			(set-long sift (+ at +sift_fact_columns) (elem-get ats (+ (* 2 (length tables)) (!))))) facts)
	(list sift mem levels_at +levels_most most (map (# (second (elem-get tables (first %0)))) facts)))

(defun wide-back (wide level number)
	; (wide-back wide num num) -> (turn ...)
	;the turns to a position, by the number of each
	(enum-bind +wide wide mem levels_at most)
	(defq out (list))
	(while (> level 0)
		(defq at (+ levels_at (* (+ (* level most) number) +sift_at_size)))
		(push out (buf-get mem (+ at +sift_at_turn) +type_ushort))
		(setq number (buf-get mem (+ at +sift_at_from) +type_uint) level (dec level)))
	(reverse out))

(defun wide-ways (wide ways)
	; (wide-ways wide (way ...)) -> ((turn ...) ...)
	;from where each fact is so, of the first ones alone if it is given fewer, the turns to where none of those is off at
	;all: all noted of the first level that has any
	(enum-bind +wide wide sift mem levels_at levels most fars)
	(defq level 0 count 1 first_one (apply (const shorts) ways) off (reduce! (# (+ %0 (elem-get %1 %2))) (list fars ways) 0) out (list)
		none (fill (ints) (inc (getf sift +sift_set_mask)) 0) scores (* +sift_scores_most +int_size) clear_scores (fill (nums) (/ scores +long_size) 0))
	(buf-set mem levels_at +sift_at_size (fill (nums) (/ +sift_at_size +long_size) 0))
	(buf-set mem levels_at (* (length first_one) +short_size) first_one)
	(setf sift +sift_facts (length ways))
	(if (= off 0) (push out (list)))
	(while (and (empty? out) (> count 0) (< (inc level) levels))
		(obj-set sift (+ +str_data +sift_scores) scores clear_scores)
		(setf-> sift (+sift_from_at (+ levels_at (* level most +sift_at_size))) (+sift_from_count count) (+sift_to_count 0) (+sift_ends 0)
			(+sift_to_at (+ levels_at (* (inc level) most +sift_at_size))))
		(sift-do sift +sift_do_count mem)
		(buf-set mem (getf sift +sift_set_at) (* (length none) +int_size) none)
		;the worst that there is room for, and for how many of those. As some are there more than once there may be room
		;left after it, and then some more that are worse, so that the better are always in before them
		(defq seen 0 worst 0 room most turns_at_it +sift_again)
		(while (> turns_at_it 0)
			(while (and (<= (defq more (+ seen (get-uint sift (+ +sift_scores (* worst +int_size))))) room) (< worst (dec +sift_scores_most)))
				(setq seen more)
				(++ worst))
			(setf-> sift (+sift_worst worst) (+sift_left (- room seen)))
			(setq count (sift-do sift +sift_do_keep mem) turns_at_it (if (or (= worst (dec +sift_scores_most)) (> (* count 8) (* most 7))) 0 (dec turns_at_it))
				room (+ room (- most count))))
		(++ level)
		(times (min (getf sift +sift_ends) +sift_ends_most) (push out (wide-back wide level (get-long sift (+ +sift_end (* (!) +long_size))))))
		(task-slice))
	out)

(defun fact-held (fact by marks)
	; (fact-held fact turning ((place way mark) ...)) -> way
	;which way a fact is, of the cube turned so, by what is marked and where that is
	(defq names (place-names (elem-get fact +fact_places)) out (reduce (lambda (out &ignore) (push out 0)) names (nums)) m (elem-get *turnings* by))
	(each (lambda ((place way mark)) (elem-set out (find (str (list (turned m place) (if way (turned m way)))) names) mark)) marks)
	(find (nums-dot out (elem-get fact +fact_worths)) (elem-get fact +fact_keys)))

(defun order-odd (order)
	; (order-odd (num ...)) -> 0 | 1
	;is it an odd number of swaps from being in order
	(defq seen (fill (nums) (length order) 0) odd 0)
	(each (lambda (to)
			(defq at (!))
			(when (= (elem-get seen at) 0)
				(while (= (elem-get seen at) 0) (elem-set seen at 1) (setq at (elem-get order at) odd (logxor odd 1)))
				(setq odd (logxor odd 1)))) order)
	odd)

(defun places-now (pieces position some_of)
	; (places-now (piece ...) nums (num ...)) -> (num ...)
	;of some of the pieces, by whose home each now is, as its number among them
	(defq homes (map (# (str (first (elem-get pieces %0)))) some_of))
	(map (# (find (str (turned (elem-get *turnings* (elem-get position %0)) (first (elem-get pieces %0)))) homes)) some_of))

(defun big-known (pieces stickers)
	; (big-known (piece ...) num) -> ((num ...) ...)
	;the numbers of the pieces with so many stickers, a list for each kind of place, but the one in the middle of a side
	(defq kinds (Lmap))
	(each (lambda ((home some_of))
			(defq at (!) kind (home-kind home))
			(and (= (length some_of) stickers) (< (length (filter (const (# (= %0 0))) home)) 2)
				(. kinds :update kind (# (push (ifn %0 (list)) at))))) pieces)
	(defq out (list))
	(. kinds :each (lambda (kind ids) (push out ids)))
	out)

(defun way-to (from to)
	; (way-to way way) -> turning
	(some (# (if (eql (turned %0 from) to) (!))) *turnings*))

(defun side-fact (pieces turns ids face runs)
	; (side-fact (piece ...) (turn ...) (num ...) face ((turn ...) ...)) -> fact
	;where those of a side's colour are, of the pieces of the sides of one kind of place, by runs of turns
	(fact-made (map (# (list (first (elem-get pieces %0)) :nil)) ids)
		(reduce (# (push %0 (if (= (second (first (second (elem-get pieces %1)))) face) 1 0))) ids (nums)) runs turns))

(defun sides-made (pieces turns faces kinds runs odd most)
	; (sides-made (piece ...) (turn ...) ((face turning) ...) ((num ...) ...) ((turn ...) ...) :t|:nil num) -> (wide facts)
	;a search by runs of turns that puts some of the sides, each kind of piece there is of them: a fact for each of both,
	;(fact turning colour ids), by a table for each kind, of the first of the sides, which the others are turned to, and
	;the runs to runs there are. If odd the order of the edge pieces is to be even at its end, which each inner layer that
	;is turned once changes
	(defq count (length turns) costs (map (const length) runs) where (Lmap) low_of (# (elem-get (elem-get turns %0) +turn_low)) outer (low_of 0)
		made (map (# (side-fact pieces turns %0 (first (first faces)) runs)) kinds)
		tables (map (lambda (fact) (defq table (elem-get fact +fact_table)) (list table (ways-off table costs '(0)))) made) facts (list) rows (list))
	(each (# (. where :insert (str %0) (!))) runs)
	(each (lambda ((face held))
			(defq as_held (map! (# (turn-held turns (!) held)) '() 0 count)
				row (reduce (lambda (out run) (push out (. where :find (str (map (# (elem-get as_held %0)) run))))) runs (nums)))
			(each (# (push facts (list %0 held face %1)) (push rows (list (!) row))) made kinds)) faces)
	(when odd
		(push rows (list (length tables) (reduce (lambda (out &ignore) (push out (!))) runs (nums))))
		(push tables (list (reduce (lambda (out way)
				(each (lambda (run) (push out (logxor way (logand (length (filter (# (and (/= (% %0 3) 2) (/= (low_of %0) 0) (/= (low_of %0) outer))) run)) 1)))) runs)
				out) '(0 1) (nums)) (nums 0 1))))
	(list (wide-made tables rows costs most) facts))

(defun sides-now (pieces position facts)
	; (sides-now (piece ...) nums (fact ...)) -> (way ...)
	(map (lambda ((fact held face ids))
			(fact-held fact held (reduce (lambda (out id)
				(bind '(home ((& its_colour) &ignore)) (elem-get pieces id))
				(if (= its_colour face) (push out (list (turned (elem-get *turnings* (elem-get position id)) home) :nil 1)) out)) ids (list)))) facts))

(defun side-swaps (pieces turns ids)
	; (side-swaps (piece ...) (turn ...) (num ...)) -> ((turn ...) ...)
	;the turns that put three of some pieces of the sides one where the next was, and leave all the rest of them, and the
	;top and bottom, as they were: an inner layer, another with a face turned before it and back after, and both of
	;those back
	(defq centres (filter (# (= (length (second (elem-get pieces %0))) 1)) (map! (const !) '() 0 (length pieces))) colour (# (second (first (second (elem-get pieces %0)))))
		marks (reduce (# (push %0 (if (and (find %1 ids) (> (colour %1) +face_down)) (+ 16 %1) (colour %1)))) centres (nums))
		held (filter (# (< (elem-get marks %0) 16)) (map! (const !) '() 0 (length marks)))
		orders (fact-orders (map (# (list (first (elem-get pieces %0)) :nil)) centres) (map! (const !) '() 0 (length turns)) turns) none (nums) made (# (splice %0 none (elem-get orders %1)))
		about (# (elem-get (elem-get turns %0) +turn_axis)) outer (elem-get (first turns) +turn_low)
		quarters (filter (# (/= (% %0 3) 2)) (map! (const !) '() 0 (length turns))) inner (filter (# (/= (elem-get (elem-get turns %0) +turn_low) outer)) quarters)
		faces (filter (# (= (elem-get (elem-get turns %0) +turn_low) outer)) quarters) seen (Lmap) out (list))
	(each (lambda (one)
			(defq with_one (made marks one))
			(each (lambda (face)
					(defq with_face (made with_one face))
					(each (lambda (two)
							(unless (= (about two) (about face))
								(defq run (list one face two (turn-back face) (turn-back one) face (turn-back two) (turn-back face))
									now (reduce! made (list run) (made with_face two) 3) key (str now))
								(and (every (# (= (elem-get now %0) (elem-get marks %0))) held) (nql now marks) (not (. seen :find key))
									(. seen :insert key :t) (push out run)))) inner))
				(filter (# (/= (about %0) (about one))) faces))
			(task-slice)) inner)
	out)

(defun sides-steps (pieces turns)
	; (sides-steps (piece ...) (turn ...)) -> ((faces runs odd most) ...)
	;the searches that put the sides, one after the other. Of a cube of four all six at once. Of one of five, the top; the
	;bottom, by turns that leave the top as it was, an inner layer, the bottom, and that layer back; and then the other
	;four, by the faces and the layers that are across from the top, which leave both
	(defq all (map! (const !) '() 0 (length turns)) low_of (# (elem-get (elem-get turns %0) +turn_low)) outer (low_of 0) upright (# (= (elem-get (elem-get turns %0) +turn_axis) 0))
		to (lambda (face by) (list face (some (# (and (eql (turned %0 (elem-get *face_ways* face)) (elem-get *face_ways* by)) (or (= by +face_up) (eql (turned %0 (first *face_ways*)) (first *face_ways*))) (!))) *turnings*)))
		singles (map (const list) (filter (# (/= (low_of %0) 0)) all)) faces (filter (# (= (low_of %0) outer)) all)
		leave_top (cat faces (filter (# (and (upright %0) (/= (low_of %0) 0) (/= (low_of %0) outer))) all))
		there_back (lambda (layers between) (reduce (lambda (out layer) (each (# (push out (list layer %0 (turn-back layer)))) between) out) layers (list))))
	(ifn (some (# (= (low_of %0) 0)) all)
		(list (list (map! (# (to (!) +face_up)) '() 0 (length *face_ways*)) singles :t +sides_most))
		(list (list (list (list +face_up 0)) singles :nil +side_most)
			(list (list (list +face_down 0)) (cat (map (const list) leave_top)
				(there_back (filter (# (and (not (upright %0)) (/= (low_of %0) outer))) all) (filter (# (= (/ %0 3) (/ (named-turn turns "D") 3))) all))) :nil +side_most)
			(list (map (# (to %0 +face_front)) (list +face_front +face_back +face_right +face_left)) (cat (map (const list) leave_top)
				(there_back (filter (# (and (upright %0) (= (low_of %0) 0))) all) (filter (# (not (upright %0))) faces))
				(reduce (# (cat %0 (side-swaps pieces turns %1))) (big-known pieces 1) (list))) :t +sides_most))))

(defun big-runs (pieces turns)
	; (big-runs (piece ...) (turn ...)) -> ((turn ...) ...)
	;the turns in a row that leave every side its colour and put some of an edge by others: an inner layer, some of the
	;faces, and it back, however the cube is held. What is in the middle of an edge is looked at by both its sides, as it
	;may be either way up where it is
	(defq sides (list) edges (list) marks (nums) places (list) outer (elem-get (first turns) +turn_low))
	(each (lambda ((home some_of))
			(cond
				((= (length some_of) 1) (push sides (length places)) (push places (list home :nil)) (push marks (inc (second (first some_of)))))
				((/= (length some_of) 2))
				((find 0 home) (each (lambda ((way &ignore)) (push edges (length places)) (push marks (+ 16 (length places))) (push places (list home way))) some_of))
				(:t (push edges (length places)) (push marks (+ 16 (length places))) (push places (list home :nil))))) pieces)
	(defq orders (fact-orders places (map! (const !) '() 0 (length turns)) turns) none (nums) made (# (splice %0 none (elem-get orders %1)))
		named (# (named-turn turns %0)) layer (# (/ %0 3)) about (# (elem-get (elem-get turns %0) +turn_axis))
		faces (filter (# (= (elem-get (elem-get turns %0) +turn_low) outer)) (map! (const !) '() 0 (length turns)))
		edges_key (lambda (marked) (str (map (# (elem-get marked %0)) edges))) found (Lmap)
		keep (lambda (marked run)
			;the first of those that do the same
			(and (every (# (= (elem-get marked %0) (elem-get marks %0))) sides) (not (. found :find (defq key (edges_key marked)))) (. found :insert key run))))
	(. found :insert (edges_key marks) :nil)
	(each (lambda (inner)
			(defq before (made marks inner) after (turn-back inner) across (filter (# (/= (about %0) (about inner))) faces))
			(each (lambda (one)
					(defq with_one (made before one))
					(each (lambda (two)
							(unless (= (layer two) (layer one))
								(defq with_two (made with_one two))
								(each (lambda (three)
									(unless (= (layer three) (layer two)) (keep (made (made with_two three) after) (list inner one two three after)))) across))) faces)
					(task-slice)) across)
			(each (lambda (text)
					(defq run (cat (list inner) (map named (split text " ")) (list after)))
					(keep (reduce made run marks) run)) +edge_flips))
		(map named '("2U" "2U'" "2U2")))
	;each as it is however the cube is held, the once
	(defq out (list) seen (Lmap))
	(. found :each (lambda (key run)
		(if run (times +turnings
			(defq held (!) run_held (map (# (turn-held turns %0 held)) run) name (str run_held))
			(unless (. seen :find name)
				(. seen :insert name :t)
				(push out run_held))))))
	out)

(defun fact-key (fact where)
	; (fact-key fact ((place way) ...)) -> num
	;the num of a fact with what is marked at those places
	(defq names (place-names (elem-get fact +fact_places)) out (fill (nums) (length names) 0))
	(each (# (elem-set out (find %0 names) 1)) (place-names where))
	(nums-dot out (elem-get fact +fact_worths)))

(defun edge-bonds (pieces ids)
	; (edge-bonds (piece ...) (num ...)) -> (((num way) (num way)) ...)
	;each two that are to be by each other: of a cube of four the two of an edge, and of one of five each of those and
	;what is in the middle of that, by a side of it, as that may be either way up. The side is the one that is where that
	;of the first is, as the cube is turned to where the first of these is that of them
	(defq colours (# (str (sort (map (const second) (second (elem-get pieces %0))) (const -)))) homes (# (first (elem-get pieces %0)))
		middles (filter (# (and (= (length (second (elem-get pieces %0))) 2) (find 0 (homes %0)))) (map! (const !) '() 0 (length pieces))) first_id (first ids) first_way :nil)
	(reduce (lambda (out id)
			(defq mate (some (# (and (/= %0 id) (eql (colours %0) (colours id)) %0)) (if (empty? middles) ids middles)))
			(cond
				((nempty? middles)
					(defq held (elem-get *turnings* (way-to (homes id) (homes first_id))) ways (map (const first) (second (elem-get pieces mate))))
					(unless first_way (setq first_way (first ways)))
					(push out (list (list id :nil) (list mate (some (# (if (eql (turned held %0) first_way) %0)) ways)))))
				((> mate id) (push out (list (list id :nil) (list mate :nil))))
				(out)))
		ids (list)))

(defun bond-now (pieces position held bond)
	; (bond-now (piece ...) nums turning bond) -> ((place way) ...)
	;where both of it are, of the cube turned so
	(defq by (elem-get *turnings* held))
	(map (lambda ((id way))
			(defq now (elem-get *turnings* (elem-get position id)))
			(list (turned by (turned now (first (elem-get pieces id)))) (if way (turned by (turned now way))))) bond))

(defun edges-made (pieces turns ids runs most)
	; (edges-made (piece ...) (turn ...) (num ...) ((turn ...) ...) num) -> (wide facts moves)
	;the search that puts each edge by its own, by turns of the faces and runs that leave the sides: a fact for every two
	;that are to be by each other, (fact turning bond), by one table of where two such can be
	(defq all (map! (const !) '() 0 (length turns)) outer (elem-get (first turns) +turn_low) homes (# (first (elem-get pieces %0)))
		solved (fill (nums) (length pieces) 0) bonds (edge-bonds pieces ids) first_bond (first bonds)
		places (reduce (lambda (out (home some_of))
				(cond
					((/= (length some_of) 2) out)
					((find 0 home) (each (lambda ((way &ignore)) (push out (list home way))) some_of) out)
					((push out (list home :nil))))) pieces (list))
		marked (place-names (bond-now pieces solved 0 first_bond))
		fact (fact-made places (reduce (# (push %0 (if (find %1 marked) 1 0))) (place-names places) (nums)) all turns)
		moves (cat (map (const list) (filter (# (= (elem-get (elem-get turns %0) +turn_low) outer)) all)) runs)
		;together is where turning the whole of it puts those of the one that are
		ends (map! (# (find (fact-key fact (bond-now pieces solved (!) first_bond)) (elem-get fact +fact_keys))) '() 0 +turnings)
		off (ways-off (elem-get fact +fact_table) (map (lambda (&ignore) 1) turns) ends) far (map (# (if (= %0 0) 0 (+ +edge_far %0))) off) where (Lmap))
	(each (# (. where :insert (str %0) (!))) moves)
	(defq facts (map (lambda (bond) (list fact (way-to (homes (first (first bond))) (homes (first (first first_bond)))) bond)) bonds)
		rows (map (lambda ((& held &ignore))
			(defq as_held (map! (# (turn-held turns (!) held)) '() 0 (length turns)))
			(list 0 (reduce (lambda (out run) (push out (. where :find (str (map (# (elem-get as_held %0)) run))))) moves (nums)))) facts))
	(list (wide-made (list (list (runs-table (elem-get fact +fact_table) (length turns) moves) far)) rows (map (const length) moves) most) facts moves))

(defun edges-now (pieces position facts)
	; (edges-now (piece ...) nums (fact ...)) -> (way ...)
	(map (lambda ((fact held bond)) (find (fact-key fact (bond-now pieces position held bond)) (elem-get fact +fact_keys))) facts))

(defun turns-made (pieces turns position way)
	; (turns-made (piece ...) (turn ...) nums (turn ...)) -> nums
	(reduce (# (twist-turned pieces (elem-get turns %1) %0)) way position))

(defun as-three (pieces position three)
	; (as-three (piece ...) nums (piece ...)) -> nums
	;where each piece of a cube of three is, by a bigger one whose sides and edges are each put together: a corner as the
	;same corner, and an edge as what is in the middle of that, or any of it if nothing is
	(defq colours (# (str (sort (map (const second) (second %0)) (const -)))) named (map colours pieces))
	(reduce (lambda (out piece)
			(defq ids (filter (# (eql (elem-get named %0) (colours piece))) (map! (const !) '() 0 (length pieces))))
			(push out (if (= (length (second piece)) 1) 0
				(elem-get position (or (some (# (if (find 0 (first (elem-get pieces %0))) %0)) ids) (first ids))))))
		three (nums)))

(defun three-odd? (three position)
	; (three-odd? (piece ...) nums) -> :t | :nil
	;are two of its edges, and not two of its corners, one for the other, or the other way about: no turns of a cube of
	;three do that
	(defq of (lambda (many) (order-odd (places-now three position (filter (# (= (length (second (elem-get three %0))) many)) (map! (const !) '() 0 (length three)))))))
	(/= (of 2) (of 3)))

(defun big-sides (pieces turns position)
	; (big-sides (piece ...) (turn ...) nums) -> :nil | (turn ...)
	;the turns that put every side of one colour
	(defq kinds (big-known pieces 1) wings (some (# (if (= (length %0) 24) %0)) (big-known pieces 2)))
	(reduce (lambda (way (faces runs odd most))
			(when way
				(bind '(wide facts) (sides-made pieces turns faces kinds runs odd most))
				(defq now (turns-made pieces turns position way) ways (sides-now pieces now facts)
					found (wide-ways wide (if odd (push ways (order-odd (places-now pieces now wings))) ways)))
				(if (nempty? found) (cat way (apply (const cat) (map (# (elem-get runs %0)) (first found)))))))
		(sides-steps pieces turns) (list)))

(defun big-reduced (pieces turns three position)
	; (big-reduced (piece ...) (turn ...) (piece ...) nums) -> :nil | (way position)
	;the turns to where it is as one of three, and where it is then
	(when (defq way (big-sides pieces turns position))
		(defq position (turns-made pieces turns position way) best :nil swap (map (# (named-turn turns %0)) (split +edge_swap " ")))
		(bind '(wide facts moves) (edges-made pieces turns (some (# (if (= (length %0) 24) %0)) (big-known pieces 2)) (big-runs pieces turns) +edges_most))
		;of those found the one that is least with what it may need after it
		(each (lambda (found)
				(defq edges (apply (const cat) (map (# (elem-get moves %0)) found)) after (turns-made pieces turns position edges))
				(if (three-odd? three (as-three pieces after three)) (setq edges (cat edges swap) after (turns-made pieces turns after swap)))
				(if (or (not best) (< (length edges) (length (first best)))) (setq best (list edges after))))
			(wide-ways wide (edges-now pieces position facts)))
		(if best (list (turns-joined (cat way (first best)) turns) (second best)))))

;module
(export-symbols '(as-three big-reduced big-sides big-runs big-known named-turn turn-held))
(env-pop)
