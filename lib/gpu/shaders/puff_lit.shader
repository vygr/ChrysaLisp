;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A puff, a pixel shader, lib/gpu/particles.inc's, for
; particle_vertex.shader's puffs, facing the eye, and discs, square to
; their axis: dust, smoke, a canopy's leaves, grains of rock, embers, a
; blast's fire, a motor's exhaust, each the circle limit of a shard,
; rounded 0.5, its edge feathered over soft, (shard-cover). Its colour
; glowing of itself, or if lit in the light the app gives, the same all
; over a draw, each piece its own shade by so much; as thick at its
; middle as most, fading as it grows old, evenly or held and then going.
; Seen through.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")
(import "lib/gpu/shaders/spark.shader")

;seen through, so a stack of one colour blends whichever order it is
;drawn in
(defseen)

;its colour, and the light on it if lit
(definput :vec3 colour light)
;how much of what is behind it it hides at its middle when new, 1 if
;lit, 0 glowing, how much a piece's own shade darkens it, 0 to 1, 0 if
;held as it fades, its alpha 1 less its age squared, else 1 less its
;age, how round, 0.5 a disc, and how far in from its edge it fades
(definput :float most 1.0 0.0 1.0)
(definput :float lit 0.0 0.0 1.0)
(definput :float vary 0.25 0.0 1.0)
(definput :float hold 0.0 0.0 1.0)
(definput :float rounded 0.5 0.0 0.5)
(definput :float soft 0.35 0.0 0.5)

;where on it, its own shade, and how much is left of it, 1 new to 0 gone
(defvarying :vec3 local)
(defvarying :float shade fade)

(defun main :vec4 (:vec2 frag)
	(defq age (- 1.0 fade)
		alpha (* most (ease 0.0 1.0 (shard-cover (:xy local) rounded soft)) (mix fade (- 1.0 (* age age)) hold)))
	(if (> lit 0.5)
		(vec4 (* colour (+ (- 1.0 vary) (* vary shade)) light alpha) alpha)
		(vec4 colour alpha)))
