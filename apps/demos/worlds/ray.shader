;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the glow of a laser's beam, a pixel shader for
; ./level_vertex.shader on a flat strip at its height: white hot along the
; middle, its colour to each side of that, gone to nothing at the edge, and
; never quite still.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;its colour, how much of it there is, 0 to 1, and the time
(definput :vec3 colour)
(definput :float strong seconds)

(defseen)

(defvarying :vec3 place facing local skin shade_at)

(defun main :vec4 (:vec2 frag)
	(defq off (abs (:z local)) left (max 0.0 (- 1.0 off)) ends (- 1.0 (ease 0.9 1.0 (abs (:x local))))
		stir (+ 0.8 (* 0.4 (noise3 (vec3 (* 7.0 (:x local)) (* 9.0 seconds) 0.0))))
		hot (- 1.0 (ease 0.04 0.16 off)) a (* strong ends (min 1.0 (+ hot (* 0.75 stir left left)))))
	(vec4 (mix colour (vec3 1.0 0.85 0.8) hot) (if (> (:y facing) 0.0) a 0.0)))
