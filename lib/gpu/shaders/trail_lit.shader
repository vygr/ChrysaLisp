;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The trail of an engine or a missile's motor, or a burst of fire, a pixel
; shader. It goes with particle_vertex.shader, specks of
; lib/gpu/particles.inc.
;
; A speck of an engine's trail is a faint glow of its colour, round and
; soft edged, seen through, so what is behind it shows, a fighter most
; of all; fainter as it fades. Drawn over what is behind it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;seen through, so specks blend whichever order they are drawn in
(defseen)

;its colour, and how much of what is behind it it hides at its middle
;when new
(definput :vec3 hot)
(definput :float most)

;where on the speck, and how much is left of it, 1 new to 0 gone
(defvarying :vec3 local)
(defvarying :float fade)

(defun main :vec4 (:vec2 frag)
	(defq r (length (:xy local)))
	(if (>= r 1.0) (return (vec4 0.0)))
	(vec4 hot (* most (- 1.0 (ease 0.3 1.0 r)) fade)))
