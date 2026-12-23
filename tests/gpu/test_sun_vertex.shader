;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A flat thing for the sun's map, for lib/gpu/sun_map.lisp: its corners
; across and up the map, at one depth from the sun, which the sun's view
; there is, as lib/gpu/shaders/sun_depth.shader wants it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defattr :vec2 corner)
(definput :float depth 0.5)
(defvarying :float sun_depth)

(defun main :vec4 ()
	(setq sun_depth depth)
	(vec4 (:x corner) (:y corner) depth 1.0))
