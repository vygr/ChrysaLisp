;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Space, the glow round a buoy's lamp, a vertex shader, for
; glow_lit.shader.
;
; Two triangles, a square of corners -1 to 1, (sky-verts), turned to
; face the eye where the lamp is, as big as the glow. The corner is
; handed on.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(definput :vec3 middle)
(definput :float size)
(definput :vec3 right up)
(definput :mat4 lens)

(defattr :vec2 corner)

(defvarying :vec2 square)

(defun main :vec4 ()
	(setq square corner)
	(* lens (vec4 (+ middle (* (+ (* right (:x corner)) (* up (:y corner))) size)) 1.0)))
