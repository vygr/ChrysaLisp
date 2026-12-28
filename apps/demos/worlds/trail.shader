;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the light a ball leaves behind it, a pixel shader for
; ./trail_vertex.shader: a wall of light, white hot along its top, seen
; through at its sides, and the glow about it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/kind.shader")
(import "./marks.inc")

(defseen)

;its colour, and how much there is of it
(definput :vec3 colour)
(definput :float cover)

(defvarying :vec3 on)
(defvarying :float left part)

(defun main :vec4 (:vec2 frag)
	(defq off (abs (:y on)) inside (max 0.0 (- 1.0 (dot (:xy on) (:xy on)))) shown (* cover left))
	(cond
		((kind-to part +trail_part_glow) (return (vec4 colour (* cover (min 1.0 (* left inside inside))))))
		((kind-to part +trail_part_side) (return (vec4 (mix colour (vec3 1.0) (* 0.5 (pow (:z on) 6.0))) (* shown (+ 0.55 (* 0.4 (:z on))))))))
	(vec4 (mix (vec3 1.0) colour (clamp (/ (- off 0.45) 0.3) 0.0 1.0)) shown))
