;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, a piece of what flies up, a pixel shader for
; lib/gpu/shaders/particle_vertex.shader's puffs, ./puff.inc's: a soft
; round one, of dust, snow or water, a leaf, a straw, a chip of stone or a
; bubble, each its own way round and its own shade, the three that are hard
; turning as they fly.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;seen through
(defseen)

;its colour and the light on it, how much of what is behind it it hides at
;its middle, how far in from its edge it fades, and what it is, ./puff.inc's
;+puff_as
(definput :vec3 colour light)
(definput :float most soft what)

;where on it, a circle of half across, its own shade, and how much is left
;of it, 1 new to 0 gone
(defvarying :vec3 local)
(defvarying :float shade fade)

(defun main :vec4 (:vec2 frag)
	(defq turn (+ (* 6.2832 shade) (* (- shade 0.5) 14.0 fade)) c (cos turn) s (sin turn) x (+ (* c (:x local)) (* s (:y local))) y (- (* c (:y local)) (* s (:x local)))
		far (length (:xy local)) tone (+ 0.7 (* 0.45 shade)) edge 0.0 last (* most (ease 0.0 0.35 fade)) own (* colour light tone))
	(cond
		((< what 0.5) ;soft, gone thin as it goes
			(setq edge (- 0.5 far) last (* most fade)) (setq edge (ease 0.0 soft edge)))
		((< what 1.5) ;a leaf, a rib down it
			(setq edge (ease 0.0 0.05 (- (* 0.24 (- 1.0 (* 4.2 x x))) (abs y))) own (* own (if (< (abs y) 0.025) 1.5 (if (> y 0.0) 1.05 0.8)))))
		((< what 2.5) ;a straw
			(setq edge (* (ease 0.0 0.03 (- 0.075 (abs y))) (ease 0.0 0.03 (- 0.48 (abs x))))))
		((< what 3.5) ;a chip, five sides to it, and lit down the one
			(defq side (max (max (dot (vec2 x y) (vec2 1.0 0.0)) (dot (vec2 x y) (vec2 0.31 0.95))) (max (max (dot (vec2 x y) (vec2 -0.81 0.59)) (dot (vec2 x y) (vec2 -0.6 -0.8))) (dot (vec2 x y) (vec2 0.5 -0.87)))))
			(setq edge (ease 0.0 0.04 (- (* 0.38 (+ 0.75 (* 0.3 shade))) side)) own (* own (if (> (+ x (* 0.6 y)) 0.05) 1.35 0.75))))
		(:t ;a bubble: its edge, and the light in it
			(setq edge (max (* (ease 0.0 0.05 (- 0.48 far)) (+ 0.18 (* 0.8 (ease 0.3 0.46 far)))) (- 1.0 (ease 0.05 0.12 (length (- (:xy local) (vec2 0.16 0.18)))))) own colour)))
	(vec4 (min own (vec3 1.0)) (* edge last)))
