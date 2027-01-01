;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a part lit by the sun, a vertex shader: the mesh of a thing,
; the beanstalk's, a corner where it is, 1, and its normal, placed by
; its matrix, model, as lib/gpu/shaders/part_reversed_vertex.shader, in
; a frame whose depth is reversed.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defreversed)

(definput :mat4 model lens)

(defattr :vec4 position)
(defattr :vec3 normal)

(defvarying :vec3 place facing local)

(defun main :vec4 ()
	(defq at (* model position) n (:xyz (* model (vec4 normal 0.0))))
	(setq place (:xyz at) local (:xyz position) facing n)
	(* lens at))
