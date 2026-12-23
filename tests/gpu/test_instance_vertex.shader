;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A small square drawn as many, for lib/gpu/render_instance.lisp: each vertex a
; corner of it, each instance where its middle is and its colour,
; (definstance).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defattr :vec2 corner)
(definstance :vec2 at)
(definstance :vec3 tint)
(defvarying :vec3 colour)

(defun main :vec4 ()
	(setq colour tint)
	(vec4 (+ (* (:x corner) 0.2) (:x at)) (+ (* (:y corner) 0.2) (:y at)) 0.5 1.0))
