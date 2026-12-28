;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Particles, a vertex shader, lib/gpu/particles.inc: each piece an
; instance of the mesh of its shape, where its way has taken it since it
; was thrown, pulled by gravity if there is any. A shard turned about its
; axis by its spin, scaled by its size; a streak drawn out along its way,
; square to the line from the eye, its width its size, no less than so
; many pixels, as long as long and shorter as it fades; a speck a square
; facing the eye, its size its half width, no less than so many pixels; a
; disc of exhaust a shard square to its axis, and a puff one facing the
; eye, each its size the circle in it.
; In a world that wraps, a piece is where it is nearest the eye.
; particle_reversed_vertex.shader is this in a frame whose depth is
; reversed: a change to the one is made to the other.
;
; The pixel shader is the app's: it reads place, facing, local, the
; corner of the mesh, a shard's made exact, fade, 1 new to 0 gone,
; shade, a number of the piece's own from 0 to 1, and form, a
; +particle of lib/gpu/kinds.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/kind.shader")
(import "lib/gpu/kinds.inc")

;how the world is seen, the eye and its right and up, gravity, and how
;wide the world is each way if it wraps, 0 a way it does not; the time,
;seconds, how long a piece lasts, how wide a pixel is a metre off, the
;least pixels across a streak or a speck is, and how long a streak is
(definput :mat4 lens)
(definput :vec3 eye right up gravity wrap)
(definput :float seconds life pixel pixels long)

;a corner of the shape, its normal, and the shape's form
(defattr :vec3 corner normal)
(defattr :float shape)

;a piece: where it was thrown from, its velocity, its spin's axis, and
;how fast it spins, how big it is and when it was thrown
(definstance :vec3 from vel axis more)

(defvarying :vec3 place facing local)
(defvarying :float fade shade form)

(defun turned :vec3 (:vec3 v k :float c s)
	;v turned about the unit k by the angle of cosine c and sine s
	(+ (* v c) (* (cross k v) s) (* k (* (dot k v) (- 1.0 c)))))

(defun main :vec4 ()
	(defq age (- seconds (:z more)) at (+ from (* vel age) (* gravity (* 0.5 age age))) to (- at eye))
	;where it is nearest the eye, round a world that wraps
	(when (> (dot wrap wrap) 0.0)
		(setq to (- to (* wrap (floor (+ (/ to (max wrap (vec3 0.0001))) 0.5)))) at (+ eye to)))
	(setq fade (- 1.0 (/ age life)) form shape local corner
		shade (fract (* 37.0 (+ (:x axis) (:y axis) (:z axis)))))
	(defq wide (max (:y more) (* (length to) pixel pixels)))
	(cond
		((kind-to shape +particle_shard)
			;its corners a unit from its middle and a third of a turn apart,
			;made here, the mesh's corner saying only which, so the edge its
			;pixel shader finds, (shard-edge), is of the triangle drawn
			(defq turn (* (:x more) age) c (cos turn) s (sin turn)
				tip (if (> (:y corner) 0.0) (vec3 0.0 1.0 0.0)
					(vec3 (if (> (:x corner) 0.0) "0.8660254" "-0.8660254") -0.5 0.0)))
			(setq local tip place (+ at (* (turned tip axis c s) (:y more))) facing (turned normal axis c s)))
		((kind-to shape +particle_streak)
			;square to the line from the eye and its way now
			(defq way (normalize (+ vel (* gravity age))) square (cross to way))
			(if (< (dot square square) 0.0001) (setq square (cross way (vec3 1.0 0.0 0.0))))
			(defq side (normalize square) lift (cross way side) half (* 0.5 wide))
			(setq place (+ at (* side (* (:x corner) half)) (* lift (* (:y corner) half))
					(* way (* (:z corner) long fade)))
				facing (+ (* side (:x normal)) (* lift (:y normal)) (* way (:z normal)))))
		((kind-from shape +particle_puff)
			;a puff, a shard's corners round its middle facing the eye, its
			;size the circle they hold
			(setq local (if (> (:y corner) 0.0) (vec3 0.0 1.0 0.0)
					(vec3 (if (> (:x corner) 0.0) "0.8660254" "-0.8660254") -0.5 0.0))
				place (+ at (* (+ (* right (:x local)) (* up (:y local))) (* 2.0 wide))) facing (normalize (- eye at))))
		((kind-from shape +particle_disc)
			;a disc of exhaust, a shard's corners round its middle, its size
			;the circle they hold, square to its axis, the way its motor went,
			;not turned to the eye: stacked along a trail they fill its width
			;seen from the side, and are round seen from behind
			(defq k (normalize axis) across (cross k (vec3 0.0 1.0 0.0)))
			(if (< (dot across across) 0.0001) (setq across (cross k (vec3 1.0 0.0 0.0))))
			(defq side (normalize across) lift (cross k side)
				tip (if (> (:y corner) 0.0) (vec3 0.0 1.0 0.0)
					(vec3 (if (> (:x corner) 0.0) "0.8660254" "-0.8660254") -0.5 0.0)))
			(setq local tip place (+ at (* (+ (* side (:x tip)) (* lift (:y tip))) (* 2.0 wide))) facing k))
		(:t
			(setq place (+ at (* (+ (* right (:x corner)) (* up (:y corner))) wide)) facing (normalize (- eye at)))))
	(* lens (vec4 place 1.0)))
