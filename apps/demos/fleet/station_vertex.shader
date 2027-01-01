;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a part of the station, a vertex shader for
; ./station_lit.shader: its mesh, ./station.inc, a corner where it is, 1,
; its normal, its mark, how far along, round and its kind, and the way
; along its face its mark along grows, (station-tangents), placed by its
; matrix, model, in a frame whose depth is reversed.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defreversed)

(definput :mat4 model lens)

(defattr :vec4 position)
(defattr :vec3 normal mark tangent)

(defvarying :vec3 place facing marks way)

(defun main :vec4 ()
	(defq at (* model position) n (:xyz (* model (vec4 normal 0.0))))
	(setq place (:xyz at) facing n marks mark way (:xyz (* model (vec4 tangent 0.0))))
	(* lens at))
