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
(defconst nest_looks 1024 nest_steps 96 nest_near 0.002 nest_wider 0.0002)

(defun nest-four :vec4 (:int at)
	(vec4 (elem-get nest_rows at) (elem-get nest_rows (+ at 1)) (elem-get nest_rows (+ at 2)) (elem-get nest_rows (+ at 3))))

;where in the rows a thing is, by its number
(defun nest-thing :int (:int which)
	(+ (int (elem-get nest_rows +nest_head_things)) (* which +nest_thing_size)))

;how far along a way a ray goes into a box and comes out, one over the way
(defun nest-span :vec2 (:vec3 from over lo hi)
	(defq a (* (- lo from) over) b (* (- hi from) over) in (min a b) out (max a b))
	(vec2 (max (:x in) (max (:y in) (:z in))) (min (:x out) (min (:y out) (:z out)))))

(defun nest-over :vec3 (:vec3 way)
	(defq least "0.000001")
	(/ 1.0 (vec3 (if (< (abs (:x way)) least) least (:x way)) (if (< (abs (:y way)) least) least (:y way)) (if (< (abs (:z way)) least) least (:z way)))))

;how far along a way, from in to out, a ray meets a thing, below 0 if it does not
(defun thing-met :float (:vec3 from way :int at :float in out)
	(defq on (nest-four at) turn (nest-four (+ at +nest_thing_turn_w)) big (elem-get nest_rows (+ at +nest_thing_big)) shape (int (:w on))
		p (/ (quatw-back turn (- from (:xyz on))) big) w (quatw-back turn way)
		mid (shape-four shape) half (shape-four (+ shape +nest_shape_half_x))
		;by its own box, that is turned as it is
		span (nest-span p (nest-over w) (- (:xyz mid) (:xyz half)) (+ (:xyz mid) (:xyz half)))
		along (max (/ in big) (:x span)) end (min (/ out big) (:y span)))
	(for (n 0 nest_steps)
		(if (> along end) (return -1.0))
		(defq off (:x (shape-at (+ p (* w along)) shape)))
		(if (< off (+ nest_near (* along nest_wider))) (return (* along big)))
		(setq along (+ along (* off (:w half)))))
	-1.0)

;what a ray meets first that is asked to go so far, or any at all: how far
;along, below 0 for nothing, and which thing
(defun nest-met :vec2 (:vec3 from way :float most :bool any)
	(defq row 0 rows (int (elem-get nest_rows +nest_head_rows)) over (nest-over way) best most which -1.0)
	(for (n 0 nest_looks)
		(if (>= row rows) (break))
		(defq at (+ +nest_head_size (* row +nest_size)) lo (nest-four at) hi (nest-four (+ at +nest_hi_x))
			span (nest-span from over (:xyz lo) (:xyz hi)) in (max (:x span) 0.0) out (min (:y span) best))
		(cond
			;one whose low is over its high is nothing's
			((or (> in out) (> (:x lo) (:x hi))) (setq row (int (:w lo))))
			(:t (setq row (+ row 1))
				(when (> (:w hi) 0.5)
					(defq along (thing-met from way (nest-thing (- (int (:w hi)) 1)) in out))
					(when (>= along 0.0)
						(setq best along which (- (:w hi) 1.0))
						(if any (break)))))))
	(vec2 (if (< which 0.0) -1.0 best) which))

;a place as a thing has it, and a way out of it as the world has it
(defun nest-in :vec3 (:vec3 p :int at)
	(/ (quatw-back (nest-four (+ at +nest_thing_turn_w)) (- p (:xyz (nest-four at)))) (elem-get nest_rows (+ at +nest_thing_big))))

;the way out of a thing at a place on it, by how far off it four places about
;that are
(defun nest-out :vec3 (:vec3 p :int at)
	(defq in (nest-in p at) shape (int (elem-get nest_rows (+ at +nest_thing_shape))) out (vec3 0.0))
	(for (n 0 4)
		(defq to (vec3 (if (or (= n 0) (= n 3)) 1.0 -1.0) (if (or (= n 2) (= n 3)) 1.0 -1.0) (if (or (= n 1) (= n 3)) 1.0 -1.0)))
		(setq out (+ out (* to (:x (shape-at (+ in (* to 0.02)) shape))))))
	(normalize (quatw-turn (nest-four (+ at +nest_thing_turn_w)) out)))
