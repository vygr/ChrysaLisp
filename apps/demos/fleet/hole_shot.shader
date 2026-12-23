;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Where a bolt or a missile is seen, a pixel shader, (shots-mask), in the
; red of the picture hole_front.shader has the alpha of: it is not bent by
; the black hole bomb, so how it is turned into that is seen.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvarying :vec3 place facing local)

(defun main :vec4 (:vec2 frag)
	(vec4 1.0 0.0 0.0 0.0))
