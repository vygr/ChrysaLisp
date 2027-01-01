;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Walking a sector, plan.inc: a world of lib/physics, all that is in the
; way a box fixed in it, and the player a ball.
;
; The ball goes on one level, beside every box that stands on the floor,
; and what it meets is by its mask: a box's type is how high its top is,
; and the ball meets those too high to be stepped onto from where its feet
; are. Its feet are on whatever a cast down from them finds, or falling to
; it, so stairs, a crate and the floor are the one thing, a top.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/physics/world.inc")
(import "./plan.inc")

;what a body is: the player, the floor, which it never meets but stands on,
;and what is in its way by its top, each of the lower a stair higher
(bits +walk_type 0 (bit player ground low mid high wall))

;a walk: its world, the player's thing of it, how high its feet are, how
;fast it falls, and how high its eye is, which comes to its feet over a
;moment, not a step
(enums +walk_state 0
	(enum world player feet fall eye))

(defq +walk_eye 1.62d)

;module
(env-push)

;how high the tops of a type are at most; how wide the player is, half of
;it, and the level its ball is on; how fast it falls, and its eye comes to
;where it goes, a second; the furthest it goes in one step of the world,
;short of its width, so it is never past the middle of what it meets; how
;deep the floor and how thick the gate is
(defq +walk_tops (list quote (list (list +walk_type_low 0.5d) (list +walk_type_mid 0.9d) (list +walk_type_high 1.3d)))
	+walk_radius 0.3d +walk_level 0.2d +walk_fall 12d +walk_ease 12d +walk_stride 0.1d
	+walk_ground 0.5d +gate_thick 0.4d +walk_far 50d +walk_down (doubles 0d -1d 0d)
	+walk_solid (bit-mask +walk_type_low +walk_type_mid +walk_type_high +walk_type_wall)
	+walk_opaque (bit-mask +walk_type_wall))

(defun walk-type (top)
	; (walk-type top) -> type
	;what a box whose top is so high is
	(ifn (some (lambda ((type most)) (if (<= top most) type)) +walk_tops) +walk_type_wall))

(defun walk-mask (feet)
	; (walk-mask feet) -> mask
	;what is in the way of feet so high: all too high to be stepped onto
	(reduce (lambda (mask (type most)) (if (<= most (+ feet +step_high 0.1d)) mask (logior mask type)))
		+walk_tops +walk_type_wall))

(defun walk-box (world group x z wide deep top &optional base)
	; (walk-box world group x z wide deep top [base])
	;a box fixed in the world, so wide and deep either way of its middle,
	;from the floor, or a base, to its top
	(setd base 0d)
	(defq half (* (- top base) 0.5d))
	(. world :fix group :box (doubles x (+ base half) z) (list :box wide half deep)
		:type (walk-type top) :mask +walk_type_player))

(defun walk-runs (plan fnc)
	; (walk-runs plan fnc)
	;(fnc column row count top) of each run of tiles along a row that are as
	;high as each other and not the floor, a solid one's top the highest
	;ceiling there is
	(enum-bind +plan plan columns rows ceils)
	(defq highest (reduce (const max) ceils))
	(each! (lambda ()
			(defq row (!) from 0 was :nil)
			(each! (lambda ()
					(defq high (if (< (!) columns) (plan-floor plan (!) row)))
					(unless (eql high was)
						(and was (/= was 0d) (fnc from row (- (!) from) (if (< was 0d) highest was)))
						(setq from (!) was high)))
				'() 0 (inc columns)))
		'() 0 rows))

(defun walk-make (plan)
	; (walk-make plan) -> walk
	;the world of a sector, its gate shut, the player at its start
	(enum-bind +plan plan columns rows start gate crates)
	(defq world (Physics :nil +tile) across (* (n2d columns) +tile 0.5d) down (* (n2d rows) +tile 0.5d))
	(. world :fix :floor :floor (doubles (- across +tile_half) (neg +walk_ground) (- +tile_half down))
		(list :box across +walk_ground down) :type +walk_type_ground :mask +walk_type_player)
	(walk-runs plan (lambda (column row count top)
		(bind '(x z) (plan-at column row))
		(defq half (* (n2d count) +tile_half))
		(walk-box world :walls (+ x (- half +tile_half)) z half +tile_half top)))
	(each (lambda ((column row))
			(bind '(x z) (plan-at column row))
			(walk-box world :walls x z +crate_wide +crate_deep +crate_high))
		crates)
	;the wall over the gate, as the rooms it is between may be higher
	(bind '(x z) (apply plan-at gate))
	(walk-box world :gate x z +tile_half +gate_thick +wall_high)
	(if (> (defq highest (reduce (const max) (elem-get plan +plan_ceils))) +wall_high)
		(walk-box world :walls x z +tile_half +tile_half highest +wall_high))
	(bind '(x z) (apply plan-at start))
	(defq feet (apply plan-floor (cat (list plan) start)))
	(list world (. world :add :player (doubles x +walk_level z) (list :sphere +walk_radius)
			:bounce 0d :grind 0d :type +walk_type_player :mask (walk-mask feet))
		feet 0d (+ feet +walk_eye)))

(defun walk-open (walk)
	; (walk-open walk)
	;the gate no longer in the way
	(. (elem-get walk +walk_state_world) :unfix :gate))

(defun walk-sees? (walk from to)
	; (walk-sees? walk from to) -> :t | :nil
	;no wall, nor the gate shut, between two places
	(defq way (nums-sub to from) far (vec-length way))
	(or (<= far 0d)
		(not (. (elem-get walk +walk_state_world) :cast from (nums-scale way (recip far)) far 0d +walk_opaque))))

(defun walk-ground (walk x z)
	; (walk-ground walk x z) -> double
	;the top under a place, of what can be stepped onto from the feet
	(enum-bind +walk_state walk world feet)
	(defq from (+ feet +step_high)
		hit (. world :cast (doubles x from z) +walk_down +walk_far 0d (bit-mask +walk_solid +walk_type_ground)))
	(if hit (- from (second hit)) 0d))

(defun walk-place (walk)
	; (walk-place walk) -> (x z)
	(bind '(x & z) (. (. (elem-get walk +walk_state_world) :mover) :place (elem-get walk +walk_state_player)))
	(list x z))

(defun walk-step (walk vx vz dt)
	; (walk-step walk vx vz dt) -> eye
	;the player moved on so fast along the ground for a time, slid along what
	;is in its way, its feet then on what is under it or falling to it;
	;where its eye is
	(enum-bind +walk_state walk world player feet fall eye)
	(defq drift (. (. world :mover) :vel player)
		steps (max 1 (n2i (ceil (/ (* (sqrt (+ (* vx vx) (* vz vz))) dt) +walk_stride)))) part (/ dt (n2d steps)))
	(times steps
		(elem-set drift 0 vx)
		(elem-set drift 1 0d)
		(elem-set drift 2 vz)
		(. world :step part)
		;what it met pushes it along the ground alone
		(elem-set (. (. world :mover) :place player) 1 +walk_level)
		(bind '(x z) (walk-place walk))
		(defq ground (walk-ground walk x z))
		(cond
			((>= ground feet) (setq feet ground fall 0d))
			(:t (setq fall (+ fall (* +walk_fall part)) feet (max ground (- feet (* fall part))))))
		(elem-set walk +walk_state_feet feet)
		(. world :mask player (walk-mask feet)))
	(setq eye (+ eye (* (- (+ feet +walk_eye) eye) (min 1d (* dt +walk_ease)))))
	(elem-set walk +walk_state_fall fall)
	(elem-set walk +walk_state_eye eye)
	(bind '(x z) (walk-place walk))
	(doubles x eye z))

;module
(export-symbols '(walk-make walk-open walk-sees? walk-place walk-step))
(env-pop)
