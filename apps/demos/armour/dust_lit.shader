;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, the dust a part blasted out of being leaves, a pixel shader,
; for lib/gpu/shaders/particle_reversed_vertex.shader's specks,
; lib/gpu/particles.inc.
;
; A speck of the dust is a soft round puff of its colour, concrete's
; and plaster's or a tree's leaves', lit by the day as a
; building is, the sun's light where it is up and the sky's, each its
; own shade, thinning as it spreads and fading as it grows old. Drawn
; over what is behind it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;seen through, so specks blend whichever order they are drawn in
(defseen)

;the way the light comes from and its colour, the sky above, and the
;dust's colour
(definput :vec3 sun daylight above dust)

;where on the speck, its own shade, and how much is left of it, 1 new to
;0 gone
(defvarying :vec3 local)
(defvarying :float shade fade)

;how thick a speck is at its middle when new
(defconst thick 0.6)

(defun main :vec4 (:vec2 frag)
	(defq r (length (:xy local)) age (- 1.0 fade))
	(if (>= r 1.0) (return (vec4 0.0)))
	(defq alpha (* thick (- 1.0 (ease 0.2 1.0 r)) (- 1.0 age))
		grey (mix (vec3 (dot above (vec3 0.3 0.59 0.11))) above 0.4)
		lit (+ (* daylight (* 1.2 (max (:y sun) 0.0))) (* grey 1.4) (vec3 0.06))
		colour (* dust (+ 0.75 (* 0.25 shade)) lit))
	(vec4 (* colour alpha) alpha))
