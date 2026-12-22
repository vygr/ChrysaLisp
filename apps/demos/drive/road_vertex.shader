;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The road, a vertex shader, for road_lit.shader.
;
; A vertex of a piece of the road, chunk.inc, where it is in the
; world, its normal, how far along the road and across it, and 1 for
; the concrete of a bridge. The pixel shader is handed those, how far
; into the haze it is, and where it is in the sun's map and the cars'.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/drive/look.shader")
(import "lib/gpu/shaders/sun_place.shader")

;how the world is seen, the sun's view, lib/gpu/sun.inc, and the cars'
;map's, near.shader; and where it is seen from
(definput :mat4 lens sun_lens near_lens fine_lens)
(definput :vec3 eye)
;how far out from a face, along its normal, the sun's map is looked up,
;a pixel and a half of it, so a face slanted along the light does not
;fall into its own place in the map, stripes of shade that ripple as the
;sun moves
(definput :float sun_push 0.0)

(defattr :vec4 position)
(defattr :vec3 normal mark)

(defvarying :vec3 place facing marks sun_at near_at fine_at)
(defvarying :float fade)

(defun main :vec4 ()
	(setq place (:xyz position) facing normal marks mark sun_at (:xyz (* sun_lens (sun-place (:xyz position) normal sun_push)))
		;the road is not in the cars' map, so it is not pushed out for it
		near_at (:xyz (* near_lens position)) fine_at (:xyz (* fine_lens position))
		fade (ease haze_near haze_far (length (- place eye))))
	(* lens position))
