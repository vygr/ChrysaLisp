;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the light a ball leaves behind it, a vertex shader for
; ./trail.shader: an instance of ./trail.inc's (trail-mesh) for each piece of
; its way, that stands on the floor from the one place to the other, and
; goes down into it as it gets old.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(definput :mat4 lens)
(definput :vec3 eye)
;the time, how long it lasts, and how far down the level is
(definput :float seconds life down)

;how far along, to which side, how high up, and which part, +trail_part
(defattr :vec4 corner)

;where from and where to, east, south and when that was; and the way to the
;side of it at each
(definstance :vec3 from to)
(definstance :vec4 sides)

(defvarying :vec3 on)
(defvarying :float left part)

(defconst tall 0.2 half 0.024 spread 0.26)

(defun main :vec4 ()
	(defq at (mix from to (:x corner)) side (mix (:xy sides) (:zw sides) (:x corner)) rest (clamp (- 1.0 (/ (- seconds (:z at)) life)) 0.0 1.0) old (min 1.0 (* 6.0 rest))
		flat (< (:w corner) 0.5) wide (* (:y corner) (if flat spread half))
		where (vec3 (+ (:x at) (* wide (:x side))) (- (if flat 0.007 (+ 0.007 (* tall old (+ 0.3 (* 0.7 rest)) (:z corner)))) down) (+ (:y at) (* wide (:y side)))))
	;what is in the ball is not to hide the rest from the ball's own eye
	(setq on (vec3 (:x at) (:y corner) (:z corner)) left (* old (clamp (/ (- (length (- where eye)) 0.22) 0.12) 0.0 1.0)) part (:w corner))
	(* lens (vec4 where 1.0)))
