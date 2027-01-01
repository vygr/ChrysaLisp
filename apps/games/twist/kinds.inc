;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Twist, the puzzles there are: the pieces of each, and every turn of it.
;
; All of them turn only by the 24 ways a cube can be put down on a table,
; *turnings*, a matrix of nine whole numbers each. So a piece is where it is as
; the puzzle is solved, its home, and one of those: where it is now is its home
; turned by that, and so is each way it faces. A position is a number for each
; piece, and a turn takes those within a span along its way from one number to
; another, *turnings_by*.
;
; A length is what leaves every home whole numbers: half a piece of a cube, half a
; side of a skewb, and so that a side of a pyraminx is 3 along the way out of it. The
; one who plays looks to z from its low side, y up, with the high x on the left.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/class/struct.inc")
(import "lib/math/quaternion.inc")
(import "lib/math/vector.inc")

;what a puzzle is cut from and how: a cube by planes along its sides; a cube by four through its middle, each across
;from corner to corner; and a pyramid of four sides by two along each of them
(enums +puzzle 0
	(enum cube skewb pyraminx))

;a puzzle: its name, how many pieces along a side, how many turns mix it well, and which +puzzle it is
(enums +kind 0
	(enum name side mixes puzzle))
(defq *twist_kinds* (list
	(list "2x2x2" 2 11 +puzzle_cube)
	(list "3x3x3" 3 25 +puzzle_cube)
	(list "4x4x4" 4 40 +puzzle_cube)
	(list "5x5x5" 5 60 +puzzle_cube)
	(list "Pyraminx" 3 12 +puzzle_pyraminx)
	(list "Skewb" 2 15 +puzzle_skewb))
	+kind_first 1)

;a piece: its home, and its stickers, each a way it faces and a colour
(enums +piece 0
	(enum home stickers))

;a turn: what it is written as, the way it is about, out of the face it is of, from how far along that to how far it
;takes the pieces, which of *turnings* it is and by what angle, which axis it is about, which layer it takes, how many
;steps of that, more than 0 by the right hand, and the turn that undoes it
(enums +turn 0
	(enum text way low high by angle axis layer step back))

;the turns of a layer are next to each other, by the right hand, by the left, and half way round
(enums +turn_to 0
	(enum right left half))

(defun turn-layer (turn) (/ turn +turn_to_size))
(defun turn-half? (turn) (= (% turn +turn_to_size) +turn_to_half))

;a layer: what a turn of it is written as, the way it is about, from how far along that to how far its pieces are, and
;from where to where a side of the puzzle is in it and in no smaller one; and which axis that is
(enums +layer 0
	(enum name way low high from to axis))

;the faces, by what each is called: the way out of it, and its colour is its number
(enums +face 0
	(enum up down front back right left))
(defq *face_ways* (list (nums 0 1 0) (nums 0 -1 0) (nums 0 0 -1) (nums 0 0 1) (nums -1 0 0) (nums 1 0 0))
	*face_names* "UDFBRL"
	;a pyraminx's corners, up, left, right and back, and the colour of the side that is across from each
	*pyraminx_ways* (list (nums 1 1 1) (nums -1 1 -1) (nums -1 -1 1) (nums 1 -1 -1)) *pyraminx_names* "ULRB"
	*pyraminx_colours* (list +face_down +face_right +face_back +face_front)
	;a skewb's, those of the top from the front left one round, and those under them. Turning by the four of them in
	;*skewb_held* leaves those as they are to each other
	*skewb_ways* (list (nums 1 1 -1) (nums -1 1 -1) (nums -1 1 1) (nums 1 1 1) (nums 1 -1 -1) (nums -1 -1 -1) (nums -1 -1 1) (nums 1 -1 1))
	*skewb_names* "FRBLfrbl" *skewb_held* '(1 3 4 6)
	;further along than any of a puzzle
	+twist_far 99)

;module
(env-push)

(defun turned (m v)
	; (turned matrix (x y z)) -> nums
	(nums (nums-dot (slice m 0 3) v) (nums-dot (slice m 3 6) v) (nums-dot (slice m 6 9) v)))

(defun turnings-made ()
	; (turnings-made) -> (nums ...)
	;each order of the axes with each of its signs, but those that are a mirror of the rest, the first as it is
	(defq out (list))
	(each (lambda ((a b c odd))
			(times 8
				(defq signs (!) m (nums 0 0 0 0 0 0 0 0 0) minus (bitcnt signs))
				(each (# (elem-set m (+ (* (!) 3) %0) (if (bits? signs (<< 1 (!))) -1 1))) (list a b c))
				(if (= (logand (+ minus odd) 1) 0) (push out m))))
		'((0 1 2 0) (1 2 0 0) (2 0 1 0) (0 2 1 1) (2 1 0 1) (1 0 2 1)))
	out)

(defq *turnings* (turnings-made) +turnings (length *turnings*))

(defun turning-find (m)
	; (turning-find matrix) -> num
	(find m *turnings*))

(defun turnings-by-made ()
	; (turnings-by-made) -> nums
	;of each two, the one that is the second and then the first, by the first's number times how many there are and the
	;second's
	(defq out (nums) columns (map (lambda (b) (map (# (nums (elem-get b %0) (elem-get b (+ %0 3)) (elem-get b (+ %0 6)))) '(0 1 2))) *turnings*))
	(each (lambda (a)
			(each (lambda ((c0 c1 c2))
					(bind '(x0 y0 z0) (turned a c0)) (bind '(x1 y1 z1) (turned a c1)) (bind '(x2 y2 z2) (turned a c2))
					(push out (turning-find (nums x0 x1 x2 y0 y1 y2 z0 z1 z2)))) columns))
		*turnings*)
	out)

(defq *turnings_by* (turnings-by-made))

(defun turning-then (first_one next_one)
	; (turning-then num num) -> num
	;turned by the one and then by the next
	(elem-get *turnings_by* (+ (* next_one +turnings) first_one)))

(defun turning-angle (which way)
	; (turning-angle num way) -> :nil | double
	;how far round a way one of *turnings* is, more than 0 by the right hand, if it is about that
	(defq m (elem-get *turnings* which))
	(when (eql (turned m way) way)
		(defq trace (+ (first m) (elem-get m 4) (last m)) off (some (# (if (eql (turned m %0) %0) :nil %0)) (list (nums 1 0 0) (nums 0 1 0) (nums 0 0 1))))
		(cond
			((not off) 0d)
			(:t (bind '(x y z) off) (bind '(u v w) (turned m off))
				(defq by (acos (/ (n2d (dec trace)) 2d)) side (nums-dot way (nums (- (* y w) (* z v)) (- (* z u) (* x w)) (- (* x v) (* y u)))))
				(if (< side 0) (neg by) by)))))

(defun turnings-quats ()
	; (turnings-quats) -> (quat ...)
	;each as a quaternion: about a way that it leaves as it is
	(defq ways (reduce (lambda (out at)
			(defq way (nums (dec (% at 3)) (dec (% (/ at 3) 3)) (dec (/ at 9))))
			(if (= at 13) out (push out way))) (map (const identity) (map! (const !) '() 0 27)) (list)))
	(map! (lambda ()
			(defq which (!))
			(some (lambda (way)
				(if (defq angle (turning-angle which way))
					(quat-axis-angle (vec-norm (nums-convert way (doubles))) angle))) ways))
		'() 0 +turnings))

(defq *turning_quats* (turnings-quats))

(defun turnings-about (way)
	; (turnings-about way) -> ((which angle) ...)
	;those that turn about a way, the clockwise one as it is looked at from out there first, then the other way, then
	;half round
	(defq out (list))
	(times +turnings
		(defq angle (turning-angle (!) way))
		(and angle (/= angle 0d) (push out (list (!) angle))))
	(defq rank (# (cond ((> (abs (second %0)) 3d) 2) ((< (second %0) 0d) 0) (1))))
	(sort out (# (- (rank %0) (rank %1)))))

(defun cube-pieces (side)
	; (cube-pieces num) -> (piece ...)
	;all there is to be seen of a cube of so many a side
	(defq out (list) edge (dec side))
	(times (* side side side)
		(defq at (!) home (nums (- (* 2 (% at side)) edge) (- (* 2 (% (/ at side) side)) edge) (- (* 2 (/ at (* side side))) edge)))
		(defq stickers (reduce (lambda (out way) (if (= (nums-dot way home) edge) (push out (list way (!)))) out) *face_ways* (list)))
		(if (nempty? stickers) (push out (list home stickers))))
	out)

(defun cube-layers (side)
	; (cube-layers num) -> (layer ...)
	;of each face its own layer and those in from it up to half way; and of what has a middle that one the once, by the
	;way of the left, the down and the front
	(defq out (list) edge (dec side))
	(each (lambda (way)
			(defq face (!) name (elem-get *face_names* face))
			(times (/ (if (find face (list +face_left +face_down +face_front)) (inc side) side) 2)
				(defq deep (!) far (- edge (* 2 deep)))
				(push out (list (cond ((= deep 0) name) ((= side 3) (elem-get '("" "E" "S" "" "" "M") face)) ((cat (str (inc deep)) name)))
					way far far (dec far) (if (= deep 0) +twist_far (inc far)) (/ face 2)))))
		*face_ways*)
	out)

(defun pyraminx-pieces ()
	; (pyraminx-pieces) -> (piece ...)
	;the four corners, what is behind each of them, and the six edges. Along the way of a corner those are at 6, 3 and 2,
	;and what is not of it at -2 and -1, where the side across from it is at -3
	(map (lambda (home)
			(list home (reduce! (lambda (out way colour)
				(if (< (nums-dot way home) 0) (push out (list (nums-scale way -1) colour))) out) (list *pyraminx_ways* *pyraminx_colours*) (list))))
		(cat (map (# (nums-scale %0 2)) *pyraminx_ways*) *pyraminx_ways*
			(map (# (nums-add (elem-get *pyraminx_ways* (first %0)) (elem-get *pyraminx_ways* (second %0)))) '((0 1) (0 2) (0 3) (1 2) (1 3) (2 3))))))

(defun pyraminx-layers ()
	; (pyraminx-layers) -> (layer ...)
	;by each corner that alone, as its letter small, that and the layer under it, and what is left
	(reduce! (lambda (out way name small)
			(push out (list small way 6 6 5 +twist_far (!)) (list name way 2 6 1 5 (!)) (list (cat "3" name) way -2 -1 (neg +twist_far) 1 (!))))
		(list *pyraminx_ways* *pyraminx_names* "ulrb") (list)))

(defun skewb-pieces ()
	; (skewb-pieces) -> (piece ...)
	;its corners, each at the very corner, and the middles of its sides
	(map (lambda (home) (list home (reduce (lambda (out way) (if (= (nums-dot way home) 1) (push out (list way (!)))) out) *face_ways* (list))))
		(cat *skewb_ways* *face_ways*)))

(defun skewb-layers ()
	; (skewb-layers) -> (layer ...)
	;by each corner the half of it that has that
	(map (# (list %1 %0 1 3 0 +twist_far %2)) *skewb_ways* *skewb_names* '(0 1 2 3 2 3 0 1)))

(defun layers-turns (layers)
	; (layers-turns (layer ...)) -> (turn ...)
	;of each layer all that it can be turned, clockwise, the other way, and half round if it can be
	(defq out (list))
	(each (lambda ((name way low high & & axis))
			(defq layer (!) begins (length out))
			(each (lambda ((by angle) mark step back)
					(push out (list (cat name mark) way low high by angle axis layer step (+ begins back))))
				(defq about (turnings-about way)) (slice '("" "'" "2") 0 (length about)) (slice '(-1 1 2) 0 (length about)) (slice '(1 0 2) 0 (length about))))
		layers)
	out)

(defun twist-puzzle (kind)
	; (twist-puzzle kind) -> +puzzle
	(elem-get (elem-get *twist_kinds* kind) +kind_puzzle))

(defun twist-layers (kind)
	; (twist-layers kind) -> (layer ...)
	(case (twist-puzzle kind)
		(+puzzle_skewb (skewb-layers))
		(+puzzle_pyraminx (pyraminx-layers))
		(:t (cube-layers (elem-get (elem-get *twist_kinds* kind) +kind_side)))))

(defun twist-made (kind)
	; (twist-made kind) -> ((piece ...) (turn ...))
	(list (case (twist-puzzle kind)
			(+puzzle_skewb (skewb-pieces))
			(+puzzle_pyraminx (pyraminx-pieces))
			(:t (cube-pieces (elem-get (elem-get *twist_kinds* kind) +kind_side))))
		(layers-turns (twist-layers kind))))

(defun twist-sides (kind)
	; (twist-sides kind) -> ((way far) ...)
	;the sides it has: the way out of each, and how far along that it is
	(case (twist-puzzle kind)
		(+puzzle_skewb (map (# (list %0 1)) *face_ways*))
		(+puzzle_pyraminx (map (# (list (nums-scale %0 -1) 3)) *pyraminx_ways*))
		(:t (defq side (elem-get (elem-get *twist_kinds* kind) +kind_side)) (map (# (list %0 side)) *face_ways*))))

(defun twist-steps (kind)
	; (twist-steps kind) -> num
	;how many steps of a layer are all the way round
	(if (= (twist-puzzle kind) +puzzle_cube) 4 3))

(defun turn-back (turns at)
	; (turn-back (turn ...) num) -> num
	;the one that undoes it
	(elem-get (elem-get turns at) +turn_back))

(defun turn-held (turns at by)
	; (turn-held (turn ...) num turning) -> num
	;which turn one is, of the puzzle turned so. A middle layer is there by the one way along its axis, so by the other it
	;is that turned back
	(enum-bind +turn (elem-get turns at) way low high step)
	(defq way (turned (elem-get *turnings* by) way) found (lambda (way_of from to many)
			(some (# (and (= (elem-get %0 +turn_step) many) (= (elem-get %0 +turn_low) from) (= (elem-get %0 +turn_high) to) (eql (elem-get %0 +turn_way) way_of) (!))) turns)))
	(or (found way low high step) (found (nums-scale way -1) (neg high) (neg low) (if (= step 2) 2 (neg step)))))

(defun twist-in? (turn home which)
	; (twist-in? turn home num) -> :t | :nil
	;does a turn take a piece that is turned so
	(<= (elem-get turn +turn_low) (nums-dot (elem-get turn +turn_way) (turned (elem-get *turnings* which) home)) (elem-get turn +turn_high)))

(defun twist-turned (pieces turn position)
	; (twist-turned (piece ...) turn nums) -> nums
	;the position there is after a turn
	(defq by (elem-get turn +turn_by))
	(defq out (nums))
	(each (lambda ((home &ignore) which)
			(push out (if (twist-in? turn home which) (turning-then which by) which)))
		pieces position)
	out)

(defun twist-solved? (pieces position)
	; (twist-solved? (piece ...) nums) -> :t | :nil
	;does each colour face the one way, whichever that is
	(defq faces (map (lambda (&ignore) :nil) *face_ways*))
	(every (lambda ((& stickers) which)
			(defq m (elem-get *turnings* which))
			(every (lambda ((way colour))
					(defq now (turned m way) had (elem-get faces colour))
					(cond (had (eql had now)) ((elem-set faces colour now)))) stickers))
		pieces position))

;module
(export-symbols '(*twist_kinds* +kind_first *face_ways* *face_names* *pyraminx_ways* *skewb_ways* *skewb_held* +twist_far *turnings* *turnings_by* *turning_quats* +turnings turned turning-then
	twist-made twist-puzzle twist-layers twist-sides twist-steps turn-back turn-held twist-in? twist-turned twist-solved?))
(env-pop)
