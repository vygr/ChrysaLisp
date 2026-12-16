;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Grains of rock, a pixel shader, +particle_grain: what a hit throws
; out, or a rock as it breaks up, Space's and Trench's. It goes with
; lib/gpu/shaders/particle_vertex.shader, specks of lib/gpu/particles.inc.
;
; A grain is a speck of rock, round and soft edged, lit by the sun and
; the nebula, each its own shade, fading as the hit grows old. Drawn
; over what is behind it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;seen through, so grains blend whichever order they are drawn in
(defseen)

;the light
(definput :vec3 sun_light pillars_light)

;where on the speck, its own shade, and how much is left of it, 1 new to
;0 gone
(defvarying :vec3 local)
(defvarying :float shade fade)

(defconst rock (vec3 0.62 0.56 0.48))

(defun main :vec4 (:vec2 frag)
	(defq r (length (:xy local)) age (- 1.0 fade))
	(if (>= r 1.0) (return (vec4 0.0)))
	(defq alpha (* (- 1.0 (ease 0.4 1.0 r)) (- 1.0 (* age age)))
		colour (* rock (+ 0.6 (* 0.4 shade)) (+ (* sun_light 1.1) pillars_light 0.08)))
	(vec4 (* colour alpha) alpha))
