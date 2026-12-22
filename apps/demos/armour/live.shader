;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, what the shaders of a live building share: a way turned by a
; quaternion, lib/gpu/shaders/quat.shader, and a leaf's detail brought
; to nothing as it nears what stands far off.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/quat.shader")

;a leaf's place l in its shape, of size s, brought to its middle as far
;as m, 0 to 1, if it is thin both ways, its middle size under half a
;metre, a frame, a bar, a sill or a band, a detail the boxes of what
;stands far off have not, wreck.inc's (wreck-far-insts)
(defun leaf-morphed :vec3 (:vec3 l s :float m)
	(defq mid (- (+ (:x s) (:y s) (:z s)) (max (max (:x s) (:y s)) (:z s)) (min (min (:x s) (:y s)) (:z s))) out l)
	(if (< mid 0.5) (setq out (mix l (vec3 0.5) m)))
	out)
