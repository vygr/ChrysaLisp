;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Drive, a car, a vertex shader, for car_lit.shader.
;
; A piece of a car, its body or one of its wheels, car.inc, an instance of
; its mesh: a vertex where it is on it, its normal and which part it is
; of, brought as far to its place and normal on the level coarser as how
; far off it is says, so none pops, placed by the instance's own three
; ways, forward, up and to its right, and where it is from the eye, small
; numbers. The pixel shader is handed where it is, its normal, its part,
; the car's paint and its second colour, how far into the haze it is and
; where it is in the sun's map and the cars'.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/drive/look.shader")
(import "lib/gpu/shaders/sun_place.shader")

;how the world is seen and where from, the sun's view, lib/gpu/sun.inc, and
;the cars' map's, near.shader; how far out from a face, along its normal,
;each map is looked up, so a face does not shade itself
(definput :mat4 lens sun_lens near_lens fine_lens)
(definput :vec3 eye)
(definput :float sun_push near_push fine_push)

(defattr :vec3 position normal)
(defattr :float part)
;its place and normal on the level coarser, lib/mesh/morph.inc, brought
;to them from morph's first distance to its second, so it is the
;coarser's shape by where that takes its place and none pops
(defattr :vec3 coarse coarse_normal)
(definput :vec2 morph)
;each piece its own: its three ways, where it is from the eye, and its
;car's paint and second colour
(definstance :vec3 way_a way_up way_b spot paint accent)

(defvarying :vec3 place facing sun_at near_at fine_at colour trim)
(defvarying :float kind fade)

(defun main :vec4 ()
	(defq blend (clamp (/ (- (length spot) (:x morph)) (- (:y morph) (:x morph))) 0.0 1.0)
		p (mix position coarse blend) pn (mix normal coarse_normal blend)
		at (+ (* way_a (:x p)) (* way_up (:y p)) (* way_b (:z p)) spot)
		n (+ (* way_a (:x pn)) (* way_up (:y pn)) (* way_b (:z pn))))
	(setq place (+ at eye) facing n kind part colour paint trim accent
		fade (ease haze_near haze_far (length at))
		sun_at (:xyz (* sun_lens (sun-place place n sun_push)))
		near_at (:xyz (* near_lens (sun-place place n near_push)))
		fine_at (:xyz (* fine_lens (sun-place place n fine_push))))
	(* lens (vec4 place 1.0)))
