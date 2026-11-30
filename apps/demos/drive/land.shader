;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The land of Drive, functions for a shader to import and for Lisp
; to ask, (shader-vp-func). How high the ground is at a place:
; rolling country of noise at a few sizes, as high as a circuit's
; hills either way, its noise moved by the circuit's seed so each
; has a land of its own; and past the circuit, hills that rise to
; the horizon, so the land has no edge to be seen. And where the woods
; are, a noise of its own, the trees thick where it is high. No
; inputs, no main.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;how big the rolling country is and how much its noise is made more,
;noise of a few sizes keeping near its middle; how big the far hills
;are and how high, and from how far out from the middle they rise to
;how far
(defconst hill_size 0.0018)
(defconst hill_gain 1.8)
(defconst far_size 0.0011)
(defconst far_height 150.0)
(defconst far_from 1400.0)
(defconst far_to 4800.0)
;the ridges of hilly country: how big, from how hilly a circuit they rise
;and how high for each more, and how many sizes of them
(defconst ridge_size 0.004)
(defconst ridge_from 10.0)
(defconst ridge_gain 2.5)

;noise at a few sizes, each half the one before and half as high, from
;0 to near 1. Each is turned and made twice as fine by the one step, so
;the sizes do not line up
(defun fbm :float ((p :vec2))
	(defq v 0.0 a 0.5 q p)
	(for (i 0 5)
		(setq v (+ v (* a (noise2 q)))
			q (vec2 (- (* (:x q) 1.6) (* (:y q) 1.2)) (+ (* (:x q) 1.2) (* (:y q) 1.6)))
			a (* a 0.5)))
	v)

;ridged noise: crests where the noise crosses its middle, sharp, and
;troughs broad between, 0 to near 1, of a few sizes
(defun ridges :float ((p :vec2))
	(defq v 0.0 a 0.6 q p)
	(for (i 0 3)
		(defq r (- 1.0 (abs (- (* 2.0 (noise2 q)) 1.0))))
		(setq v (+ v (* a r r))
			q (vec2 (- (* (:x q) 1.7) (* (:y q) 1.1)) (+ (* (:x q) 1.1) (* (:y q) 1.7)))
			a (* a 0.45)))
	v)

;how high the ground is at a place, across and along: rolling, as high as
;height either way, its noise moved by shift; in hilly country, a circuit
;of a height over ridge_from, ridges too, the higher the hillier, which
;its road, kept to its grade, goes through in tunnels; and past the
;circuit rising, by the square of how far, to the far hills
(defun ground :float ((p :vec2) (shift :vec2) (height :float))
	(defq q (+ p shift)
		far (clamp (/ (- (length p) far_from) (- far_to far_from)) 0.0 1.0)
		ridged (* (max 0.0 (- height ridge_from)) ridge_gain))
	(defq h (* height hill_gain (- (* 2.0 (fbm (* q hill_size))) 1.0)))
	(if (> ridged 0.0) (setq h (+ h (* ridged (ridges (* q ridge_size))))))
	(+ h (* far_height far far (fbm (* q far_size)))))

;how big the woods are, and their noise moved from the hills' so the two
;do not line up
(defconst woods_size 0.004)
(defconst woods_shift (vec2 731.0 -419.0))

;how much of the woods there is at a place, 0 to near 1: the trees are
;thick where it is high, few where it is low
(defun woods :float ((p :vec2) (shift :vec2))
	(fbm (* (+ p shift woods_shift) woods_size)))
