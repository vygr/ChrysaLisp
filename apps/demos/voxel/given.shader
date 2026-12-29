;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, what a place gives back of a light, a lamp's or the craft's own,
; ./lit.shader
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;what a place gives back of a light that comes to it from a way: its colour,
;the more it faces it, and a glint, the sharper the glossier it is
(defun given-back :vec3 (:vec3 dir s glance tone tint :float gloss)
	(+ (* tone (max (dot s dir) 0.0))
		(* tint (if (> gloss 0.5) (* gloss gloss 0.003 (pow (max (dot glance dir) 0.0) (pow 2.0 (+ 1.5 (* 0.4 gloss))))) 0.0))))
