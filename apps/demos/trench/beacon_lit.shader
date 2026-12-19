;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Trench, a warning beacon's lamp, a pixel shader. It goes with
; lib/gpu/shaders/part_vertex.shader, the lamp a box placed by its matrix:
; its colour, glowing of itself, the brighter where it faces the eye, and flaring
; white as the beam that turns in it comes round to the eye.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/beacon.shader")

;its colour, the eye, and how far its beam is turned to the eye, 0 to 1
(definput :vec3 colour eye)
(definput :float flare)

(defvarying :vec3 place facing local)

(defun main :vec4 (:vec2 frag)
	(vec4 (beacon-lamp colour (normalize facing) (normalize (- eye place)) flare) 1.0))
