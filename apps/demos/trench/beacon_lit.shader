;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Trench, a warning beacon's lamp, a pixel shader. It goes with
; lib/gpu/shaders/part_vertex.shader, the lamp a box placed by its matrix:
; its colour, glowing of itself, the brighter where it faces the eye, and flaring
; white as the beam that turns in it comes round to the eye.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;its colour, the eye, and how far its beam is turned to the eye, 0 to 1
(definput :vec3 colour eye)
(definput :float flare)

(defvarying :vec3 place facing local)

(defun main :vec4 (:vec2 frag)
	(defq face (abs (dot (normalize facing) (normalize (- eye place)))))
	(vec4 (min (+ (* colour (+ 0.55 (* 0.45 face))) (* (vec3 1.0 0.92 0.75) (* flare face face))) (vec3 1.0)) 1.0))
