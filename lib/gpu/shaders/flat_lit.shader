;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A part all the one colour, lit by nothing, a pixel shader for
; part_vertex.shader and part_reversed_vertex.shader: what is drawn on
; the view itself, a gauge's bar, lib/gpu/charge.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(definput :vec3 colour)

(defvarying :vec3 place facing local)

(defun main :vec4 (:vec2 frag)
	(vec4 colour 1.0))
