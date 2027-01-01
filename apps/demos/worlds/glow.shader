;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the glow about a lamp, a pixel shader for
; ./level_vertex.shader on a flat disc at its height: its colour, gone to
; nothing at the edge, over what is behind.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;its colour, and how much of it there is, 0 to 1
(definput :vec3 colour)
(definput :float strong)

(defseen)

(defvarying :vec3 place facing local skin shade_at)

(defun main :vec4 (:vec2 frag)
	(defq left (max 0.0 (- 1.0 (length (:xz local)))))
	(vec4 colour (if (> (:y facing) 0.0) (* strong left left) 0.0)))
