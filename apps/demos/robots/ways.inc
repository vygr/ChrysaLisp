;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The ways over a battle ground, ./arena.inc. A robot goes over one by a course of
; its own, a list of pieces from where it is to where it is to go, (. arena
; :route), as (course-plan) would have made it, each turned the way it is gone over,
; so what it has learnt on a course is what it needs here. What it stands on is all
; of the ground.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/collections/fmap.inc")
(import "lib/nav/graph.inc")
(import "lib/physics/jointed.inc")
(import "./arena.inc")
(import "./mind.inc")

;module
(env-push)

;what a link costs over how long it is, the harder, and to turn round for one; and
;how far a way goes, east and north
(defq +cost_hard +double_1 +cost_turn (n2d 10)
	;and one that it could not get over, metres more
	+cost_shut (n2d 150)
	;more than any ground has squares across, for each to be known by one number
	+squares_row 100
	+way_steps ''((0 1) (1 0) (0 -1) (-1 0)))

(defun square-key (east north)
	; (square-key east north) -> num
	(+ (* north +squares_row) east))

(defun way-between (a b)
	; (way-between node node) -> way
	;the way from one node to one next to it
	(defq on (- b a))
	(cond ((= on 1) +way_east) ((= on -1) +way_west) ((> on 0) +way_north) (+way_back)))

(defun way-doubles (way)
	; (way-doubles way) -> doubles
	(bind '(x z) (elem-get +way_steps way))
	(doubles (n2d x) +double_0 (n2d z)))
;module

(defclass Arena (name grade) :nil
	; (Arena name grade) -> arena
	;a battle ground as it is played on: its pieces, all there is to stand on, and
	;the graph of its nodes, a row of them after another,
	;:across of them a row and :along rows, and which of them are the :bases
	(defq pieces (arena-plan name grade) squares (Fmap 101) nodes (graph) own (map (# (course-solids (list %0))) pieces))
	(each (# (. squares :insert (square-key (elem-get %0 +piece_east) (elem-get %0 +piece_north)) (!))) pieces)
	(bind '(across along) (arena-size grade))
	(def this :across across :along along :bases (arena-bases grade) :pieces pieces :squares squares :nodes nodes :own own :solids (cat (apply (const cat) own) (list +ground_box))
		:stands (map (# (stands-floats (map (const solid-stand) %0))) own))
	(times (* across along) (graph-node nodes (piece-middle (. this :at (!)))))
	(each (lambda (piece)
			(enum-bind +piece piece kind seed hard held state east north way)
			(when (/= (% east 2) (% north 2))
				(bind '(x z) (elem-get +way_steps way))
				(graph-link nodes (. this :node (- east x) (- north z)) (. this :node (+ east x) (+ north z)))))
		pieces)

	(defmethod :node (east north)
		; (. arena :node east north) -> node
		;that of the square, one of a node
		(+ (* (/ north 2) (get :across this)) (/ east 2)))

	(defmethod :at (node)
		; (. arena :at node) -> piece
		;the square of a node
		(raise :across)
		(. this :piece (* 2 (% node across)) (* 2 (/ node across))))

	(defmethod :key (piece)
		; (. arena :key piece) -> num
		;the one number of the square of a piece
		(square-key (elem-get piece +piece_east) (elem-get piece +piece_north)))

	(defmethod :square (at)
		; (. arena :square at) -> (east north)
		;the square a place is over, there or not
		(map (lambda (v nodes) (max 0 (min (- (* 2 nodes) 2) (n2i (floor (+ (/ v +piece_long) +double_1/2)))))) (list (first at) (third at)) (list (get :across this) (get :along this))))

	(defmethod :piece (east north)
		; (. arena :piece east north) -> :nil | piece
		(if (defq i (. (get :squares this) :find (square-key east north))) (elem-get (get :pieces this) i)))

	(defmethod :link (a b)
		; (. arena :link node node) -> piece
		;that between two nodes that are linked, turned to be gone over from the one
		;to the other
		(raise :across)
		(. this :turned (. this :piece (+ (% a across) (% b across)) (+ (/ a across) (/ b across))) (way-between a b)))

	(defmethod :turned (piece to_way)
		; (. arena :turned piece to_way) -> piece
		;a piece as it is to one that goes over it that way: from its far end what
		;went up goes down, and what bent to the left bends to the right, by its seed
		(enum-bind +piece piece kind seed hard held state east north way level rise)
		(if (= to_way (way-back way)) (list kind (inc seed) hard held state east north to_way (+ level rise) (neg rise))
			(list kind seed hard held state east north to_way level rise)))

	(defmethod :path (nodes)
		; (. arena :path (node ...)) -> (piece ...)
		;the squares by way of some nodes, each linked to the next
		(defq out (list) last_way +way_north)
		(each (lambda (node)
				(defq next (if (< (inc (!)) (length nodes)) (elem-get nodes (inc (!)))) on (if next (way-between node next) last_way))
				(push out (. this :turned (. this :at node) (if (= (!) 0) on last_way)))
				(when next
					(push out (. this :link node next))
					(setq last_way on)))
			nodes)
		out)

	(defmethod :ends (at)
		; (. arena :ends at) -> (node ...)
		;the nodes a place is by: its own, or that at each end of a link, the one it is
		;come onto from first, or the nearest where there is no way
		(bind '(east north) (. this :square at))
		(cond
			((and (even? east) (even? north)) (list (. this :node east north)))
			((and (/= (% east 2) (% north 2)) (defq piece (. this :piece east north)))
				(bind '(x z) (elem-get +way_steps (elem-get piece +piece_way)))
				(list (. this :node (- east x) (- north z)) (. this :node (+ east x) (+ north z))))
			((list (graph-nearest (get :nodes this) at)))))

	(defmethod :route (at look to &optional likes shut)
		; (. arena :route at look to [likes shut]) -> ((piece ...) far)
		;the best way from a place, for one that looks that way, to another, and how
		;far along it that one is by now. likes is what a way along each lane costs,
		;times how long it is, for one not to go as the next does; shut are the squares it
		;is not to go by if there is another way, their (:key)s
		(defq nodes (get :nodes this) across (get :across this) from_ends (. this :ends at) to_ends (. this :ends to) best :nil least :nil
			cost (lambda (g a b)
				(defq piece (. this :link a b))
				(+ (if (and shut (or (find (. this :key piece) shut) (find (. this :key (. this :at b)) shut))) +cost_shut +double_0) (* (vec-dist (graph-place g a) (graph-place g b)) (+ +double_1 (* +cost_hard (elem-get piece +piece_hard)))
					(if (and likes (= (% a across) (% b across))) (elem-get likes (% a across)) +double_1))))
			cost-of (lambda (route) (reduce! (lambda (sum node) (+ sum (cost nodes (elem-get route (dec (!))) node))) (list route) +double_0 1))
			;the way one goes to an end of the link it is on, or from an end of
			;that it is to go to
			toward (lambda (ends node) (way-between (elem-get ends (- 1 (find node ends))) node)))
		(cond
			;in the one square already, the way that is to it
			((and (= (length from_ends) (length to_ends)) (every (const =) from_ends to_ends))
				(bind '(east north) (. this :square at))
				(defq piece (ifn (. this :piece east north) (first (. this :path from_ends))) off (nums-sub to at)
					way (if (= (length from_ends) 2) (elem-get piece +piece_way)
						(if (> (abs (first off)) (abs (third off))) +way_east +way_north)))
				(if (< (nums-dot off (way-doubles way)) +double_0) (setq way (way-back way)))
				(setq best (list (. this :turned piece way))))
			(:t (each (lambda (from)
					(each (lambda (end)
							(when (defq route (graph-route nodes from end cost))
								(defq sum (+ (cost-of route) (vec-dist at (graph-place nodes from)) (vec-dist to (graph-place nodes end)))
									pre (if (= (length from_ends) 2) (toward from_ends from)) post (if (= (length to_ends) 2) (way-back (toward to_ends end)))
									out (. this :path route) first_way (ifn pre (if (> (length out) 1) (elem-get (second out) +piece_way) post)))
								(and first_way (< (nums-dot look (way-doubles first_way)) +double_0) (setq sum (+ sum +cost_turn)))
								(when (or (not best) (< sum least))
									(when pre
										(elem-set (first out) +piece_way pre)
										(setq out (cat (list (. this :link (elem-get from_ends (- 1 (find from from_ends))) from)) out)))
									(when post
										(if (= (length out) 1) (elem-set (first out) +piece_way (ifn pre post)))
										(push out (. this :link end (elem-get to_ends (- 1 (find end to_ends))))))
									(setq best out least sum)))) to_ends)) from_ends)))
		(list best (. this :along best at)))

	(defmethod :along (route at)
		; (. arena :along route at) -> double
		;how far along a route one in the first square of it is: into it to its middle,
		;and out of that the way of the next
		(defq off (nums-sub at (piece-middle (first route))) into (nums-dot off (way-doubles (elem-get (first route) +piece_way))) out (nums-dot off (way-doubles (elem-get (if (> (length route) 1) (second route) (first route)) +piece_way))))
		(+ +piece_half (if (> out +double_0) (min out (* +piece_half (const (n2d 0.98)))) (max (const (* +piece_half (n2d -0.98))) (min +double_0 into)))))

	(defmethod :rows (route)
		; (. arena :rows route) -> (rows solids)
		;a route as the kernels have it, (mind-route), its solids made already
		(raise :squares :own :stands)
		(defq which (# (. squares :find (. this :key %0))))
		(list (nums-convert (first (pieces-rows route 0 0 (# (elem-get own (which %0))))) (floats))
			(apply (const cat) (map (# (elem-get stands (which %0))) route))))
)

;module
(export-symbols '())
(export-classes '(Arena))
(env-pop)
