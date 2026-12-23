;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; How much of the sun reaches a place, for lib/gpu/sun_map.lisp: white in
; the sun, black in its shade, as lib/gpu/shaders/sun.shader finds it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/sun.shader")

(definput :float texels 64.0)
(defvarying :vec3 sun_at)

(defun main :vec4 (:vec2 frag)
	(defq s (sun-lit sun_at texels 0.01))
	(vec4 s s s 1.0))
