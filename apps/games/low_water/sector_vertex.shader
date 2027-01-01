;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A sector of Low Water, a vertex shader, for sector_lit.shader: a corner of
; a mesh of bake.inc, moved by so much, as the gate's door is.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(definput :mat4 lens)
(definput :vec3 shift)

(defattr :vec3 position normal)
(defattr :float kind along)

(defvarying :vec3 place stood facing)
(defvarying :float stuff length_along)

(defun main :vec4 ()
	(setq place (+ position shift) stood position facing normal stuff kind length_along along)
	(* lens (vec4 place 1.0)))
