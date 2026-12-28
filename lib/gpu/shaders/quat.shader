;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A way turned by a quaternion, x y z w, as the Mover keeps a body's
; turn and an instance of a wreck's leaf carries it, lib/wreck/, or about
; an axis by an angle, as a particle is.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;v + 2 u x (u x v + w v), a sum at a time, so the CPU's native code,
;lib/gpu/vp.inc, has registers enough for it, the same sums in the same
;order as written whole
(defun quat-turn :vec3 (:vec4 q :vec3 v)
	(defq u (:xyz q) t (cross u v))
	(setq t (+ t (* v (:w q))))
	(setq t (cross u t))
	(+ v (* 2.0 t)))

;the same of one that is w x y z, as lib/math/quaternion.inc and a part of
;lib/physics/jointed.inc have it, and a way turned back by it
(defun quatw-turn :vec3 (:vec4 q :vec3 v)
	(defq u (:yzw q))
	(+ v (* 2.0 (cross u (+ (cross u v) (* v (:x q)))))))

(defun quatw-back :vec3 (:vec4 q :vec3 v)
	(defq u (- (:yzw q)))
	(+ v (* 2.0 (cross u (+ (cross u v) (* v (:x q)))))))

;v turned about the unit k by the angle of cosine c and sine s
(defun axis-turn :vec3 (:vec3 v k :float c s)
	(+ (* v c) (* (cross k v) s) (* k (* (dot k v) (- 1.0 c)))))
