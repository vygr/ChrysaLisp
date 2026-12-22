;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a leaf of a ship's hull drawn from the sun into its map,
; lib/gpu/sun.inc, a vertex shader: each of its instances, as
; ./block_vertex.shader has them, seen by the sun's lens, what is nearer
; the sun than the map flattened onto its near face. It goes with
; lib/gpu/shaders/sun_depth.shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/vessel.shader")

(definput :mat4 model sun_lens)
(definput :float drop 0.0)

(defattr :vec4 position)
(defattr :vec3 normal)
(definstance :vec4 at turn size start own)

(defvarying :float sun_depth)

(defun main :vec4 ()
	(defq l (- (vessel-place (:xyz position) (:xyz at) (:xyz start) (:xyz size) turn own) (vec3 0.0 drop 0.0))
		p (* sun_lens (* model (vec4 l 1.0))))
	(setq sun_depth (:z p))
	(vec4 (:x p) (:y p) (max (:z p) 0.01) (:w p)))
