;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What a ray meets of the things of a nest, ./nest.inc: gone through as
; ./names.inc says, and of each thing whose box is met its shape,
; ./shape.shader, in a space of its own, so one moved or turned is a few
; numbers sent and its shape is none the wiser.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./shape.shader")

(defbuffer nest_rows :float :read)

;rows a ray looks at at the most, steps it takes at one thing, and how near
;is on it, that much more the further the ray has come
(defconst nest_looks 4096 nest_steps 128 nest_near 0.002 nest_wider 0.0002
	;how near is on it for one that has used up its steps, as one along a hollow may
	nest_spent 0.1
	;how many rounds of a world that goes round a ray goes through at the most, and how
	;far on from the side of one it is in the next
	nest_rounds 8 nest_over_side 0.001)

(defun nest-four :vec4 (:int at)
	(vec4 (elem-get nest_rows at) (elem-get nest_rows (+ at 1)) (elem-get nest_rows (+ at 2)) (elem-get nest_rows (+ at 3))))

;how far along a way a ray goes into a box and comes out, one over the way
(defun nest-span :vec2 (:vec3 from over lo hi)
	(defq a (* (- lo from) over) b (* (- hi from) over) in (min a b) out (max a b))
	(vec2 (max (:x in) (max (:y in) (:z in))) (min (:x out) (min (:y out) (:z out)))))

(defun nest-over :vec3 (:vec3 way)
	(defq least "0.000001")
	(/ 1.0 (vec3 (if (< (abs (:x way)) least) least (:x way)) (if (< (abs (:y way)) least) least (:y way)) (if (< (abs (:z way)) least) least (:z way)))))

;how far round the world goes each way, 0 a way it does not
(defun nest-around :vec3 ()
	(:xyz (nest-four +nest_round_at)))

;a place, or a way from one to another, where it is in the one round there is, about 0
(defun nest-home :vec3 (:vec3 p round)
	(- p (* round (floor (+ (/ p (max round (vec3 1.0))) 0.5)))))

;how far a ray from a place in that goes till it is over the side, by one way and by all
(defun nest-side-by :float (:float at over round)
	(if (> round 0.0) (* (- (if (< over 0.0) (* -0.5 round) (* 0.5 round)) at) over) 1000000.0))

(defun nest-leave :float (:vec3 at over round)
	(+ nest_over_side (max 0.0 (min (nest-side-by (:x at) (:x over) (:x round)) (min (nest-side-by (:y at) (:y over) (:y round)) (nest-side-by (:z at) (:z over) (:z round)))))))

;how far a place, from its middle, is off a shape that is whole, below 0 in it: a ball,
;or a box whose edges are round
(defun whole-off :float (:vec3 p half :bool ball :float round)
	(if ball (return (- (length p) (:x half))))
	(defq d (- (abs p) (- half (vec3 round))))
	(- (+ (length (max d (vec3 0.0))) (min (max (:x d) (max (:y d) (:z d))) 0.0)) round))

;how far along a way, from in to out, a ray meets one, below 0 if it does not
(defun whole-met :float (:vec3 p w half :bool ball :float round in out)
	(when ball
		(defq mid (- (dot p w)) deep (- (* (:x half) (:x half)) (dot (+ p (* w mid)) (+ p (* w mid)))))
		(if (< deep 0.0) (return -1.0))
		(defq reach (sqrt deep) along (max in (- mid reach)))
		(return (if (> along (min out (+ mid reach))) -1.0 along)))
	;in its box is in it, but by the edges, that are round
	(if (> in out) (return -1.0))
	(if (<= round 0.0) (return in))
	(defq along in off 0.0)
	(for (n 0 nest_steps)
		(setq off (whole-off (+ p (* w along)) half :nil round))
		(if (< off (+ nest_near (* along nest_wider))) (return along))
		(setq along (+ along off))
		(if (> along out) (return -1.0)))
	(if (< off nest_spent) along -1.0))

;how far along a way, from in to out, a ray meets a thing, below 0 if it does not
(defun thing-met :float (:vec3 from way :int at :float in out)
	(defq on (nest-four at) turn (nest-four (+ at +nest_thing_turn_w)) big (elem-get nest_rows (+ at +nest_thing_big)) shape (int (:w on))
		p (/ (quatw-back turn (- from (:xyz on))) big) w (quatw-back turn way)
		mid (shape-four shape) half (shape-four (+ shape +nest_shape_half_x))
		;by its own box, that is turned as it is
		span (nest-span p (nest-over w) (- (:xyz mid) (:xyz half)) (+ (:xyz mid) (:xyz half)))
		along (max (/ in big) (:x span)) end (min (/ out big) (:y span)) off 0.0)
	(when (> (:w half) 0.5)
		(defq got (whole-met (- p (:xyz mid)) w (:xyz half) (= (int (elem-get nest_shapes (+ shape +nest_shape_size))) +nest_kind_ball)
			(elem-get nest_shapes (+ shape +nest_shape_size +nest_part_round)) along end))
		(return (if (< got 0.0) -1.0 (* got big))))
	(for (n 0 nest_steps)
		(if (> along end) (return -1.0))
		(setq off (:x (shape-at (+ p (* w along)) shape)))
		(if (< off (+ nest_near (* along nest_wider))) (return (* along big)))
		(setq along (+ along off)))
	(if (< off nest_spent) (* along big) -1.0))

;the row of the box of the two in one that a ray comes to first, or of the other: by
;which way from one to the other is most of it
(defun nest-side :int (:vec4 link :int row :vec3 way :bool nearer)
	(defq along (int (abs (:z link))) go (if (= along +nest_way_x) (:x way) (if (= along +nest_way_y) (:y way) (:z way))) on (> (* go (:z link)) 0.0))
	(if nearer (if on (+ row 1) (int (:y link))) (if on (int (:y link)) (+ row 1))))

;what a ray meets first of a run, that is asked to go so far, or any at all: how
;far along, below 0 for nothing, and where in the rows that thing is. Down into
;the nearer of two, up again, and down into the further if that is not past what
;has been met by then
(defun nest-run-met :vec2 (:vec3 from way over :int run :float most :bool any)
	(defq head (nest-four (* run +nest_run_size)) rows (int (:x head)) links (int (:z head)) things (int (:w head))
		row 0 down :t best most got -1.0)
	(if (< (:y head) 0.5) (return (vec2 -1.0 -1.0)))
	(for (n 0 nest_looks)
		(cond
			(down
				(defq at (+ rows (* row +nest_size)) lo (nest-four at) hi (nest-four (+ at +nest_hi_x))
					span (nest-span from over (:xyz lo) (:xyz hi)) in (max (:x span) 0.0) out (min (:y span) best))
				(cond
					;one whose low is over its high is nothing's
					((or (> in out) (> (:x lo) (:x hi))) (setq down :nil))
					((> (:w hi) 0.5)
						(defq thing (+ things (* (- (int (:w hi)) 1) +nest_thing_size)) along (thing-met from way thing in out))
						(when (>= along 0.0)
							(setq best along got (float thing))
							(if any (break)))
						(setq down :nil))
					(:t (setq row (nest-side (nest-four (+ links (* row +nest_link_size))) row way :t)))))
			(:t
				(if (= row 0) (break))
				(defq up (int (elem-get nest_rows (+ links (* row +nest_link_size)))) link (nest-four (+ links (* up +nest_link_size))))
				(if (= row (nest-side link up way :t))
					(setq row (nest-side link up way :nil) down :t)
					(setq row up)))))
	(vec2 (if (< got 0.0) -1.0 best) got))

;the same of all there is to be seen, what is still, round after round of it if the world
;goes round, and what moves, that is there the once, where whoever sends it has it
(defun nest-met :vec2 (:vec3 from way :float most :bool any)
	(defq over (nest-over way) round (nest-around) at (nest-home from round) gone 0.0 got (vec2 -1.0 -1.0))
	(for (r 0 nest_rounds)
		(defq leave (nest-leave at over round) left (- most gone) met (nest-run-met at way over +nest_in_still (min leave left) any))
		(when (>= (:y met) 0.0)
			(setq got (vec2 (+ gone (:x met)) (:y met)))
			(break))
		(if (>= leave left) (break))
		(setq gone (+ gone leave) at (nest-home (+ at (* way leave)) round)))
	(if (and any (>= (:y got) 0.0)) (return got))
	(defq more (nest-run-met from way over +nest_in_moves (if (>= (:y got) 0.0) (:x got) most) any))
	(if (>= (:y more) 0.0) more got))

;the first row of a run from one on that is a thing's and its box within so far of a
;place, below 0 if there is none
(defun nest-touch :int (:int run from :vec3 p :float near)
	(defq head (nest-four (* run +nest_run_size)) rows (int (:x head)) count (int (:y head)) row from)
	(for (n 0 nest_looks)
		(if (>= row count) (return -1))
		(defq at (+ rows (* row +nest_size)) lo (nest-four at) hi (nest-four (+ at +nest_hi_x)))
		(cond
			((or (> (:x lo) (:x hi)) (> (box-off p (:xyz lo) (:xyz hi)) near)) (setq row (int (:w lo))))
			((> (:w hi) 0.5) (return row))
			(:t (setq row (+ row 1)))))
	-1)

;where the thing of a row that has one is
(defun nest-thing-of :int (:int run row)
	(defq head (nest-four (* run +nest_run_size)))
	(+ (int (:w head)) (* (- (int (elem-get nest_rows (+ (int (:x head)) (* row +nest_size) +nest_leaf))) 1) +nest_thing_size)))

;a place as a thing has it, the nearest to it of all that is there round a world
(defun nest-in :vec3 (:vec3 p :int at)
	(/ (quatw-back (nest-four (+ at +nest_thing_turn_w)) (nest-home (- p (:xyz (nest-four at))) (nest-around))) (elem-get nest_rows (+ at +nest_thing_big))))

;how far on a ray that is at a thing is out of the box round it, that is turned as it is
(defun nest-past :float (:vec3 p way :int at)
	(defq shape (int (elem-get nest_rows (+ at +nest_thing_shape))) mid (:xyz (shape-four shape)) half (:xyz (shape-four (+ shape +nest_shape_half_x))))
	(max 0.0 (* (:y (nest-span (nest-in p at) (nest-over (quatw-back (nest-four (+ at +nest_thing_turn_w)) way)) (- mid half) (+ mid half)))
		(elem-get nest_rows (+ at +nest_thing_big)))))

;how far off a place is a thing is, and what it is of there
(defun nest-thing-off :vec2 (:vec3 p :int at)
	(defq in (nest-in p at) shape (int (elem-get nest_rows (+ at +nest_thing_shape))) stuff (elem-get nest_rows (+ at +nest_thing_stuff)) half (shape-four (+ shape +nest_shape_half_x)) got (vec2 0.0))
	(if (> (:w half) 0.5)
		(progn (defq part (shape-four (+ shape +nest_shape_size)))
			(setq got (vec2 (whole-off (- in (:xyz (shape-four shape))) (:xyz half) (= (int (:x part)) +nest_kind_ball) (elem-get nest_shapes (+ shape +nest_shape_size +nest_part_round))) (:w part))))
		(setq got (shape-at in shape)))
	(vec2 (* (:x got) (elem-get nest_rows (+ at +nest_thing_big))) (if (> stuff 0.0) stuff (:y got))))

;the way out of a thing at a place on it: of one that is whole by the edge or the side
;it is by, else by how far off it four places about that are
(defun nest-out :vec3 (:vec3 p :int at)
	(defq in (nest-in p at) shape (int (elem-get nest_rows (+ at +nest_thing_shape))) turn (nest-four (+ at +nest_thing_turn_w)) half (shape-four (+ shape +nest_shape_half_x)) out (vec3 0.0))
	(when (> (:w half) 0.5)
		(defq from (- in (:xyz (shape-four shape))))
		(if (= (int (elem-get nest_shapes (+ shape +nest_shape_size))) +nest_kind_ball) (return (quatw-turn turn (normalize from))))
		(defq d (- (abs from) (- (:xyz half) (vec3 (elem-get nest_shapes (+ shape +nest_shape_size +nest_part_round))))) edge (max d (vec3 0.0))
			which (if (> (dot edge edge) "0.0000001") edge
				(if (and (>= (:x d) (:y d)) (>= (:x d) (:z d))) (vec3 1.0 0.0 0.0) (if (>= (:y d) (:z d)) (vec3 0.0 1.0 0.0) (vec3 0.0 0.0 1.0)))))
		(return (quatw-turn turn (normalize (* which (vec3 (if (< (:x from) 0.0) -1.0 1.0) (if (< (:y from) 0.0) -1.0 1.0) (if (< (:z from) 0.0) -1.0 1.0)))))))
	(for (n 0 4)
		(defq to (vec3 (if (or (= n 0) (= n 3)) 1.0 -1.0) (if (or (= n 2) (= n 3)) 1.0 -1.0) (if (or (= n 1) (= n 3)) 1.0 -1.0)))
		(setq out (+ out (* to (:x (shape-at (+ in (* to 0.02)) shape))))))
	(normalize (quatw-turn turn out)))

;how far off what is nearest a place is of a run, no more than so far
(defun nest-run-off :float (:int run :vec3 p :float most)
	(defq best most row 0)
	(for (n 0 nest_looks)
		(setq row (nest-touch run row p best))
		(if (< row 0) (break))
		(defq at (nest-thing-of run row))
		(setq best (min best (:x (nest-thing-off p at))) row (+ row 1)))
	best)

;and of all there is to be seen
(defun nest-off :float (:vec3 p :float most)
	(nest-run-off +nest_in_moves p (nest-run-off +nest_in_still (nest-home p (nest-around)) most)))

;what a place on a thing is of: what the thing is, or if that is not said what its shape is there
(defun nest-stuff :int (:vec3 p :int at)
	(int (:y (nest-thing-off p at))))
