;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The cars in their sun map, near.shader, a vertex shader, for
; lib/gpu/shaders/sun_depth.shader, lib/gpu/sun.inc: a vertex of a
; piece of a car, its body or a wheel, an instance as car_vertex.shader
; has it, where it is in the map's view.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;the map's view, and where the eye is, each piece placed from it
(definput :mat4 sun_lens)
(definput :vec3 eye)

(defattr :vec3 position normal)
(defattr :float part)
(definstance :vec3 way_a way_up way_b spot paint accent)

(defvarying :float sun_depth)

(defun main :vec4 ()
	(defq at (* sun_lens (vec4 (+ (* way_a (:x position)) (* way_up (:y position)) (* way_b (:z position)) spot eye) 1.0)))
	(setq sun_depth (:z at))
	at)
