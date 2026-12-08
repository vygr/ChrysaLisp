;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The cars in their sun map, near.shader, a vertex shader, for
; lib/gpu/shaders/sun_depth.shader, lib/gpu/sun.inc: a vertex of a
; piece of a car, its body or a wheel, an instance as car_vertex.shader
; has it, brought to the level coarser's shape as it is, where it is in
; the map's view.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;the map's view, and where the eye is, each piece placed from it
(definput :mat4 sun_lens)
(definput :vec3 eye)

(defattr :vec3 position normal)
(defattr :float part)
;its place and normal on the level coarser, lib/mesh/morph.inc, brought
;to them from morph's first distance to its second, so it is the
;coarser's shape by where that takes its place and none pops
(defattr :vec3 coarse coarse_normal)
(definput :vec2 morph)
(definstance :vec3 way_a way_up way_b spot paint accent)

(defvarying :float sun_depth)

(defun main :vec4 ()
	(defq p (mix position coarse (clamp (/ (- (length spot) (:x morph)) (- (:y morph) (:x morph))) 0.0 1.0))
		at (* sun_lens (vec4 (+ (* way_a (:x p)) (* way_up (:y p)) (* way_b (:z p)) spot eye) 1.0)))
	(setq sun_depth (:z at))
	at)
