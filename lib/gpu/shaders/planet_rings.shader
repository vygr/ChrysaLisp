;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A planet's rings, functions for a sky shader to import with
; planet.shader: a flat round of ice and dust about its pole, as thick
; and as bright at each distance as noise has it, with gaps through it,
; lit by the sun on the side it shines on and let through a little on
; the other, dark where the planet's shadow lies across it, and its own
; shadow on the planet. All of it in the planet's radii, from the eye,
; as that is. No inputs, no main.
;
; The rings, a vec4: how far out they start and end, where in the noise
; they are, and how thick they are, 0 none at all.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;noise of how far out a place is, so many to the width of the rings
(defun ring_noise :float (:float x at many)
	(noise3 (vec3 (+ (* x many) at) (* at 1.7) "0.5")))

;how thick the rings are so far out, 0 to 1: faint within, the great bright
;ring, the gap past it, and one less bright with a thin gap near its edge,
;each of many ringlets, the finest left out as far as fine is under 1
(defun ring_thick :float (:float r :vec4 ring :float fine)
	(defq x (/ (- r (:x ring)) (- (:y ring) (:x ring))) at (:z ring))
	(if (or (<= x 0.0) (>= x 1.0)) (return 0.0))
	(defq gap (+ 0.58 (* 0.1 (fract (* at 3.7))))
		broad (ring_noise x at 9.0) middling (ring_noise x (+ at 31.0) 34.0) small (ring_noise x (+ at 67.0) 120.0)
		body (mix (* 0.3 (ease 0.0 0.05 x)) (mix 0.95 (* 0.7 (ease 1.0 0.985 x)) (ease gap (+ gap 0.05) x)) (ease 0.2 0.25 x))
		cut (* (- 1.0 (* 0.93 (ease -0.004 0.004 (- x gap)) (ease 0.05 0.042 (- x gap))))
			(- 1.0 (* 0.9 (ease 0.007 0.004 (abs (- x 0.9)))))))
	(* (:w ring) body cut (clamp (+ 0.3 (* 0.6 broad) (* 0.45 (- middling 0.3)) (* 0.4 fine (- small 0.5))) 0.0 1.0)))

;the rings along a way d from the eye, the planet's middle c from it, up its
;pole, ground how far along the way its face is met, under 0 not at all, and
;pixel how wide one is at a distance of 1: their colour, light and dark
;their two, and how much of what is behind them they hide
(defun ring_seen :vec4 (:vec3 d c sun up :vec4 ring :vec3 light dark :float ground pixel)
	(defq down (dot d up))
	(if (or (<= (:w ring) 0.0) (< (abs down) 0.0005)) (return (vec4 0.0)))
	(defq t (/ (dot c up) down))
	(if (or (<= t 0.0) (and (> ground 0.0) (> t ground))) (return (vec4 0.0)))
	(defq q (- (* d t) c) r (length q))
	(if (or (<= r (:x ring)) (>= r (:y ring))) (return (vec4 0.0)))
	(defq thick (ring_thick r ring (ease 0.012 0.003 (/ (* t pixel) (abs down))))
		x (/ (- r (:x ring)) (- (:y ring) (:x ring))) b (dot q sun) high (dot sun up)
		;the planet's shadow across them, its edge soft
		day (if (< b 0.0) (ease 0.97 1.03 (length (- q (* sun b)))) 1.0)
		;the side the sun is on, or what comes through from it, most where
		;they are thin
		over (if (< (* high down) 0.0) 1.0 (* 0.75 (- 1.0 (* 0.8 thick))))
		glare (* 0.8 (pow (max (dot d sun) 0.0) 12.0) (- 1.0 (* 0.6 thick)))
		tone (clamp (+ (* 0.7 (ring_noise x (+ (:z ring) 11.0) 7.0)) (* 0.5 (ring_noise x (+ (:z ring) 53.0) 23.0)) -0.05) 0.0 1.0))
	(vec4 (* (mix dark light tone) (+ 0.012 (* day (+ (* over (+ 0.45 (* 0.75 (min 1.0 (* 3.0 (abs high)))))) glare)))) (min 1.0 (* 1.25 thick))))

;how much of the sun the rings leave the planet's face where its way out is
;n, 1 all of it
(defun ring_shade :float (:vec3 n sun up :vec4 ring)
	(defq high (dot sun up))
	(if (or (<= (:w ring) 0.0) (< (abs high) 0.001)) (return 1.0))
	(defq t (/ (- (dot n up)) high))
	(if (<= t 0.0) (return 1.0))
	(- 1.0 (* 0.8 (ring_thick (length (+ n (* sun t))) ring 0.3))))
