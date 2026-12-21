;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The glow of a spark, for a pixel shader of lib/gpu/sparks.inc's
; streaks: hot, white where it faces the eye, as a bolt does,
; bolt_lit.shader, dimming as it fades. And the edge of a shard, a
; triangle its corners rounded, for the pixel shader of its metal.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun spark-glow :vec3 (:vec3 hot n to_eye :float fade)
	;its colour, how it faces, the way to the eye, and how much is left of
	;it, 1 new to 0 gone
	(defq glow (* hot fade) face (abs (dot n to_eye))
		most (max (max (:x glow) (:y glow)) (:z glow))
		white (mix (* glow 1.3) (vec3 1.0) (* most most most most)))
	(min (mix (* glow 1.3) white (* face face)) (vec3 1.0)))

(defun shard-edge :float (:vec2 p :float rounded)
	;how far p is outside a shard, 0 at its edge, less inside: the triangle
	;of (particle-shard-mesh), a unit from its middle to each corner, its
	;corners rounded, 0 none to 0.5 its in circle. A triangle smaller by
	;that, and all within that of it
	(defq h (* (- 0.5 rounded) 1.7321) q (vec2 (- (abs (:x p)) h) (+ (:y p) (/ h 1.7321))))
	(if (> (+ (:x q) (* 1.7321 (:y q))) 0.0)
		(setq q (* (vec2 (- (:x q) (* 1.7321 (:y q))) (- (* -1.7321 (:x q)) (:y q))) 0.5)))
	(setq (:x q) (- (:x q) (clamp (:x q) (* -2.0 h) 0.0)))
	(- (if (> (:y q) 0.0) (- (length q)) (length q)) rounded))

(defun shard-cover :float (:vec2 p :float rounded soft)
	;how much of the pixel at p of a shard there is, (shard-edge): 1 inside,
	;0 outside, thrown away, and over soft of its edge going from 1 to 0, a
	;hard edge if soft is 0
	(defq d (shard-edge p rounded))
	(if (> soft 0.0) (clamp (/ (- d) soft) 0.0 1.0) (if (> d 0.0) 0.0 1.0)))
