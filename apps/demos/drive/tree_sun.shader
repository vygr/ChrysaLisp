;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The trees in a map of the shade, a vertex shader, for
; lib/gpu/shaders/shadow_depth.shader, lib/gpu/shadows.inc: a kind's mesh drawn
; as each tree, as tree_vertex.shader has them, where each vertex is in
; the sun's view, as it is near the eye, not yet brought to the level up.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/shadow_cast.shader")

(defattr :vec3 position normal)
(defattr :vec2 part)
(defattr :vec3 coarse coarse_normal)
(definstance :vec4 at)
(definstance :vec2 turn)
(definstance :vec3 look)
(definstance :vec2 lean)

(defvarying :float cast_depth)

(defun main :vec4 ()
	(defq c (:x turn) s (:y turn) k (:w at) kw (* k (:z look)) p position
		high (* k (+ (:y p) 1.0))
		world (+ (:xyz at) (vec3 (+ (* kw (- (* c (:x p)) (* s (:z p)))) (* high (:x lean))) high
			(+ (* kw (+ (* s (:x p)) (* c (:z p)))) (* high (:y lean)))))
		out (shadow-at world))
	(setq cast_depth (:z out))
	(shadow-cast out))
