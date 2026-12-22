;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a part lit by the sun, a vertex shader: the mesh of a thing,
; the beanstalk's, a corner where it is, 1, and its normal, placed by
; its matrix, model, as lib/gpu/shaders/part_reversed_vertex.shader, in
; a frame whose depth is reversed; and where it is in the sun's maps,
; lib/gpu/sun.inc, the station's and the close one, looked up so far out
; from its face, along its normal, that a face slanted along the light
; does not fall into its own place.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/sun_place.shader")

(defreversed)

(definput :mat4 model lens sun_lens close_lens)
(definput :float sun_push 0.0)
(definput :float close_push 0.0)

(defattr :vec4 position)
(defattr :vec3 normal)

(defvarying :vec3 place facing local sun_at close_at)

(defun main :vec4 ()
	(defq at (* model position) n (:xyz (* model (vec4 normal 0.0))) out (normalize n))
	(setq place (:xyz at) local (:xyz position) facing n
		sun_at (:xyz (* sun_lens (sun-place (:xyz at) out sun_push)))
		close_at (:xyz (* close_lens (sun-place (:xyz at) out close_push))))
	(* lens at))
