;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Trench, a part lit by the sun, a vertex shader, for turret_lit.shader:
; the mesh of a turret's base or head, a fighter, a rock, a catwalk's box,
; a corner where it is, 1, and its normal, placed by its matrix, model;
; as lib/gpu/shaders/part_vertex.shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(definput :mat4 model lens)

(defattr :vec4 position)
(defattr :vec3 normal)

(defvarying :vec3 place facing local)

(defun main :vec4 ()
	(defq at (* model position) n (:xyz (* model (vec4 normal 0.0))))
	(setq place (:xyz at) local (:xyz position) facing n)
	(* lens at))
