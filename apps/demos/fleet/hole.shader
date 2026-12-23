;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The black hole bomb, a pixel shader, apps/demos/fleet/bomb.inc, as a
; frame not the GPU's has it, among what is drawn. It goes with
; part_reversed_vertex.shader, a flat square facing the eye, as
; (bolt-glow) places it. hole_over.shader is the GPU's.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/hole_look.shader")

;seen through, drawn after what is not
(defseen)

;how far out the square goes, of its own size, how hot it is, 1 to 0, its
;clock, seconds, and how far out the bent ring is, of its size
(definput :float half heat clock bent)

;where on the square, across -1 to 1, along 0 to -1
;where on the square, across -1 to 1, along 0 to -1
(defvarying :vec3 place facing local)

(defun main :vec4 (:vec2 frag)
	(hole_look local half heat clock bent))
