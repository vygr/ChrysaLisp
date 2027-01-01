;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, a lamp on a post, a pixel shader for ./level_vertex.shader: a
; globe of glass lit from in it, white in the middle and its look's
; own colour at the edge. The light it gives is ./theme.shader's (lamps-at),
; and the glow about it ./glow.shader's.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;the eye, its colour, how much of it there is and how lit the level is
(definput :vec3 eye colour)
(definput :float cover lit_up)

(defvarying :vec3 place facing local skin shade_at)

(defun main :vec4 (:vec2 frag)
	(defq on (max (dot (normalize facing) (normalize (- eye place))) 0.0))
	(vec4 (min (* lit_up (mix (* colour 0.72) (+ (* colour 0.6) (vec3 0.6)) (* on on))) (vec3 1.0)) cover))
