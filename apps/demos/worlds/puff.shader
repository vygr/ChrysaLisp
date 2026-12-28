;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, a piece of what flies up, a pixel shader for
; lib/gpu/shaders/particle_vertex.shader's puffs, ./puff.inc's: a soft
; round one, of dust, snow or water, a leaf, a straw or a bubble, each its
; own way round and its own shade, the two that are hard turning as they
; fly. A chip off a wall has its own, ./chip.shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")
(import "lib/gpu/shaders/kind.shader")
(import "./marks.inc")

;seen through
(defseen)

;its colour and the light on it, how much of what is behind it it hides at
;its middle, how far in from its edge it fades, and what it is, a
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
		((kind-to what +puff_as_soft) ;soft, gone thin as it goes
			(setq edge (- 0.5 far) last (* most fade)) (setq edge (ease 0.0 soft edge)))
		((kind-to what +puff_as_leaf) ;a leaf, a rib down it
			(setq edge (ease 0.0 0.05 (- (* 0.24 (- 1.0 (* 4.2 x x))) (abs y))) own (* own (if (< (abs y) 0.025) 1.5 (if (> y 0.0) 1.05 0.8)))))
		((kind-to what +puff_as_straw) ;a straw
			(setq edge (* (ease 0.0 0.03 (- 0.075 (abs y))) (ease 0.0 0.03 (- 0.48 (abs x))))))
		(:t ;a bubble: its edge, and the light in it
			(setq edge (max (* (ease 0.0 0.05 (- 0.48 far)) (+ 0.18 (* 0.8 (ease 0.3 0.46 far)))) (- 1.0 (ease 0.05 0.12 (length (- (:xy local) (vec2 0.16 0.18)))))) own colour)))
	(vec4 (min own (vec3 1.0)) (* edge last)))
