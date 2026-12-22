;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Trench, a part lit by the sun, a vertex shader, for turret_lit.shader:
; the mesh of a turret's base or head, a fighter, a rock, a catwalk's box,
; a corner where it is, 1, and its normal, placed by its matrix, model;
; as lib/gpu/shaders/part_vertex.shader, and where it is in the sun's map,
; lib/gpu/sun.inc, looked up so far out from its face, along its normal,
; that a face slanted along the light does not fall into its own place.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/sun_place.shader")

(definput :mat4 model lens sun_lens)
(definput :float sun_push 0.0)

(defattr :vec4 position)
(defattr :vec3 normal)

(defvarying :vec3 place facing local sun_at)

(defun main :vec4 ()
	(defq at (* model position) n (:xyz (* model (vec4 normal 0.0))))
	(setq place (:xyz at) local (:xyz position) facing n
		sun_at (:xyz (* sun_lens (sun-place (:xyz at) (normalize n) sun_push))))
	(* lens at))
