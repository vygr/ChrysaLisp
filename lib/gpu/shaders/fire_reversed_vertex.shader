;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A fire, a vertex shader, in a frame whose depth is reversed,
; (defreversed): fire_vertex.shader's, the same in every way, a change to
; the one made to the other: the square of lib/gpu/fires.inc stood
; upright on where the fire is and turned about the up to face the eye,
; as wide and high as the fire is big, less as it is caught or dies.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defreversed)

(definput :mat4 lens)
(definput :vec3 eye)

;a corner of the square, its normal and its form, as a particle's
(defattr :vec3 corner normal)
(defattr :float shape)

;a fire: where its foot is; and how big, how hot, 0 to 1, and a number of
;its own, 0 to 1
(definstance :vec3 spot more)

;across it, -1 to 1, and up it, 0 to 1; its heat and its own number
(defvarying :vec2 uv)
(defvarying :float heat seed)

(defun main :vec4 ()
	(defq to (- eye spot) flat (max (sqrt (+ (* (:x to) (:x to)) (* (:z to) (:z to)))) 0.001)
		side (vec3 (/ (:z to) flat) 0.0 (/ (- 0.0 (:x to)) flat)) y (* 0.5 (+ (:y corner) 1.0))
		big (* (:x more) (+ 0.35 (* 0.65 (:y more)))))
	(setq uv (vec2 (:x corner) y) heat (:y more) seed (:z more))
	(* lens (vec4 (+ spot (* side (* (:x corner) big 0.6)) (vec3 0.0 (* big (- (* 1.7 y) 0.2)) 0.0)) 1.0)))
