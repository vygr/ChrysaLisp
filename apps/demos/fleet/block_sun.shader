;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a leaf of a ship's hull drawn from the sun into its map,
; lib/gpu/shadows.inc, a vertex shader: each of its instances, as
; ./block_vertex.shader has them, seen by the sun's lens, what is nearer
; the sun than the map flattened onto its near face. It goes with
; lib/gpu/shaders/shadow_depth.shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/shadow_cast.shader")
(import "apps/demos/fleet/vessel.shader")

(definput :mat4 model)
(definput :float drop 0.0)

(defattr :vec4 position)
(defattr :vec3 normal)
(definstance :vec4 at turn size start own)

(defvarying :float cast_depth)

(defun main :vec4 ()
	(defq l (- (vessel-place (:xyz position) (:xyz at) (:xyz start) (:xyz size) turn own) (vec3 0.0 drop 0.0))
		p (shadow-at (:xyz (* model (vec4 l 1.0)))))
	(setq cast_depth (:z p))
	(shadow-cast p))
