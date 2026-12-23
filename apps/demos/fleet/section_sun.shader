;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a leaf of a section of the ring drawn from the sun into its
; map, lib/gpu/sun.inc, a vertex shader: each of its instances, as
; ./section_vertex.shader has them, seen by the sun's lens, (sun-lens),
; what is nearer the sun than the map flattened onto its near face, as
; ./station_sun.shader. It goes with lib/gpu/shaders/sun_depth.shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/quat.shader")
(import "apps/demos/fleet/section_bend.shader")

(definput :mat4 sun_lens)
;the ring's frame in the world, across, along and up its axis, how far
;it has turned now and the radius of its outer face
(definput :vec3 ring_x ring_y ring_z)
(definput :float ring_angle ring_out)
;1 what has left the ring, in the world's frame, ./section_vertex.shader
(definput :float ring_flat 0.0)
(definput :float drop 0.0)

(defattr :vec4 position)
(defattr :vec3 normal)
(definstance :vec4 at turn size start own)

(defvarying :float sun_depth)

(defun main :vec4 ()
	(defq l (- (+ (:xyz at) (quat-turn turn (* (:xyz position) (:xyz size)))) (vec3 0.0 drop 0.0))
		p (* sun_lens (vec4 (if (> ring_flat 0.5) l (ring_place ring_x ring_y ring_z l (+ ring_angle (/ (:x l) ring_out)) ring_out)) 1.0)))
	(setq sun_depth (:z p))
	(vec4 (:x p) (:y p) (max (:z p) 0.01) (:w p)))
