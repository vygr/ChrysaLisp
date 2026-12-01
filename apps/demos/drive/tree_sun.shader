;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The trees in the sun's map, a vertex shader, for
; lib/gpu/shaders/sun_depth.shader, lib/gpu/sun.inc: a kind's mesh drawn
; as each tree, as tree_vertex.shader has them, where each vertex is in
; the sun's view, as it is near the eye, not yet brought to the level up.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(definput :mat4 sun_lens)

(defattr :vec3 position normal)
(defattr :vec2 part)
(defattr :vec3 coarse coarse_normal)
(definstance :vec4 at)
(definstance :vec2 turn)
(definstance :vec3 look)
(definstance :vec2 lean)

(defvarying :float sun_depth)

(defun main :vec4 ()
	(defq c (:x turn) s (:y turn) k (:w at) kw (* k (:z look)) p position
		high (* k (+ (:y p) 1.0))
		world (+ (:xyz at) (vec3 (+ (* kw (- (* c (:x p)) (* s (:z p)))) (* high (:x lean))) high
			(+ (* kw (+ (* s (:x p)) (* c (:z p)))) (* high (:y lean)))))
		out (* sun_lens (vec4 world 1.0)))
	(setq sun_depth (:z out))
	out)
