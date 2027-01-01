;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The cars in a map of the shade, a vertex shader, for
; lib/gpu/shaders/shadow_depth.shader, lib/gpu/shadows.inc: a vertex of a
; piece of a car, its body or a wheel, an instance as car_vertex.shader
; has it, brought to the level coarser's shape as it is, where it is in
; the light's view.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/shadow_cast.shader")

;where the eye is, each piece placed from it
(definput :vec3 eye)

(defattr :vec3 position normal)
(defattr :float part)
;its place and normal on the level coarser, lib/mesh/morph.inc, brought
;to them from morph's first distance to its second, so it is the
;coarser's shape by where that takes its place and none pops
(defattr :vec3 coarse coarse_normal)
(definput :vec2 morph)
(definstance :vec3 way_a way_up way_b spot paint accent)

(defvarying :float cast_depth)

(defun main :vec4 ()
	(defq p (mix position coarse (clamp (/ (- (length spot) (:x morph)) (- (:y morph) (:x morph))) 0.0 1.0))
		at (shadow-at (+ (* way_a (:x p)) (* way_up (:y p)) (* way_b (:z p)) spot eye)))
	(setq cast_depth (:z at))
	(shadow-cast at))
