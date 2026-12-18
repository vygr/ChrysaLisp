;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, what the shaders of a live building share: a way turned by a
; quaternion, x y z w, as the Mover keeps a body's turn.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun quat-turn :vec3 (:vec4 q :vec3 v)
	(defq u (:xyz q))
	(+ v (* 2.0 (cross u (+ (cross u v) (* v (:w q)))))))
