;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, a leaf of a building in a map of the light, a vertex shader,
; for lib/gpu/shaders/sun_depth.shader: as leaf_vertex.shader places it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/armour/live.shader")

(definput :mat4 sun_lens)
;how far it is brought to what stands far off, (leaf-morphed)
(definput :float morph 0.0)
;how far it has fallen, all of a draw as one, leaf_vertex.shader
(definput :float drop 0.0)

(defattr :vec4 position)
(defattr :vec3 normal)
(defattr :vec4 mark)
(defattr :float away)
(definstance :vec4 at turn size start own)

(defvarying :float sun_depth)

(defun main :vec4 ()
	(defq p (* sun_lens (vec4 (- (+ (:xyz at) (quat-turn turn (* (leaf-morphed (:xyz position) (:xyz size) morph) (:xyz size)))) (vec3 0.0 drop 0.0)) 1.0)))
	(setq sun_depth (:z p))
	(defq out p)
	;its faces hidden, (leaf-hide), each its bit in its vertices' places,
	;drawn nowhere
	(if (> (mod (floor (/ (:w start) (:w position))) 2.0) 0.5) (setq out (vec4 2.0 2.0 2.0 1.0)))
	out)
