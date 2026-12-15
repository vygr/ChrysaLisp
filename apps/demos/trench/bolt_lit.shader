;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Trench, a bolt, a pixel shader. It goes with part_vertex.shader, a
; bolt a thin box placed by its matrix from its tail to its head: white
; hot where it faces the eye, its colour to its edges, glowing of itself;
; the more of its colour's brightest it is, the whiter its core, so a bolt
; at full is white hot and a dimmer colour, a fading spark or the port's
; beam, keeps its hue.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;its colour, and the eye
(definput :vec3 colour eye)

(defvarying :vec3 place facing local)

(defun main :vec4 (:vec2 frag)
	(defq face (abs (dot (normalize facing) (normalize (- eye place)))))
	(defq most (max (max (:x colour) (:y colour)) (:z colour))
		hot (mix (* colour 1.3) (vec3 1.0) (* most most most most)))
	(vec4 (min (mix (* colour 1.3) hot (* face face)) (vec3 1.0)) 1.0))
