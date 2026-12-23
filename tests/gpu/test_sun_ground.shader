;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The ground seen from the sun, for lib/gpu/sun_map.lisp: a vertex shader,
; its corners all over the frame, and where each is in the sun's view,
; for test_sun_lit.shader, the view of no change.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defattr :vec2 corner)
(definput :float depth 0.5)
(defvarying :vec3 sun_at)

(defun main :vec4 ()
	(setq sun_at (vec3 (:x corner) (:y corner) depth))
	(vec4 (:x corner) (:y corner) 0.5 1.0))
