;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a part of the station, a vertex shader for
; ./station_lit.shader: its mesh, ./station.inc, a corner where it is, 1,
; its normal, its mark, how far along, round and its kind, and the way
; along its face its mark along grows, (station-tangents), placed by its
; matrix, model, in a frame whose depth is reversed; and where it is
; in the sun's map, lib/gpu/sun.inc, looked up so far out from its face,
; along its normal, that a face slanted along the light does not fall
; into its own place.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defreversed)

(definput :mat4 model lens sun_lens)
(definput :float sun_push 0.0)

(defattr :vec4 position)
(defattr :vec3 normal mark tangent)

(defvarying :vec3 place facing marks sun_at way)

(defun main :vec4 ()
	(defq at (* model position) n (:xyz (* model (vec4 normal 0.0))))
	(setq place (:xyz at) facing n marks mark way (:xyz (* model (vec4 tangent 0.0)))
		sun_at (:xyz (* sun_lens (vec4 (+ (:xyz at) (* (normalize n) sun_push)) 1.0))))
	(* lens at))
