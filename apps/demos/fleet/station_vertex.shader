;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a part of the station, a vertex shader for
; ./station_lit.shader: its mesh, ./station.inc, a corner where it is, 1,
; its normal, its mark, how far along, round and its kind, and the way
; along its face its mark along grows, (station-tangents), placed by its
; matrix, model, in a frame whose depth is reversed; and where it is
; in the sun's maps, lib/gpu/sun.inc, the station's and the close one,
; looked up so far out from its face, along its normal, that a face
; slanted along the light does not fall into its own place.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/sun_place.shader")

(defreversed)

(definput :mat4 model lens sun_lens close_lens)
(definput :float sun_push 0.0)
(definput :float close_push 0.0)

(defattr :vec4 position)
(defattr :vec3 normal mark tangent)

(defvarying :vec3 place facing marks sun_at close_at way)

(defun main :vec4 ()
	(defq at (* model position) n (:xyz (* model (vec4 normal 0.0))) out (normalize n))
	(setq place (:xyz at) facing n marks mark way (:xyz (* model (vec4 tangent 0.0)))
		sun_at (:xyz (* sun_lens (sun-place (:xyz at) out sun_push)))
		close_at (:xyz (* close_lens (sun-place (:xyz at) out close_push))))
	(* lens at))
