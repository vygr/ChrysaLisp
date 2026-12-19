;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The glow of a spark, for a pixel shader of lib/gpu/sparks.inc's
; streaks: hot, white where it faces the eye, as a bolt does,
; bolt_lit.shader, dimming as it fades.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun spark-glow :vec3 (:vec3 hot n to_eye :float fade)
	;its colour, how it faces, the way to the eye, and how much is left of
	;it, 1 new to 0 gone
	(defq glow (* hot fade) face (abs (dot n to_eye))
		most (max (max (:x glow) (:y glow)) (:z glow))
		white (mix (* glow 1.3) (vec3 1.0) (* most most most most)))
	(min (mix (* glow 1.3) white (* face face)) (vec3 1.0)))
