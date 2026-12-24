;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the colour of the neon of a grid, as ./grid.shader's walls and the
; light those throw on the floor by them, ./spill.shader, both have it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;by where it is, a pool a few cells wide of the one or the other
(defun neon-at :vec3 (:vec2 at :float dark)
	(defq which (ease 0.6 0.63 (noise2 (+ (vec2 3.0 14.0) (* 0.42 at)))))
	(mix (mix (vec3 0.04 0.62 1.0) (vec3 1.0 0.38 0.05) which) (mix (vec3 0.1 0.85 1.0) (vec3 1.0 0.4 0.04) which) dark))
