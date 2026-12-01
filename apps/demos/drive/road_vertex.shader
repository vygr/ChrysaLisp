;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The road, a vertex shader, for road_lit.shader.
;
; A vertex of a piece of the road, chunk.inc, where it is in the
; world, its normal, how far along the road and across it, and 1 for
; the concrete of a bridge. The pixel shader is handed those, and how
; far into the haze it is.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/drive/look.shader")

(definput :mat4 lens)
(definput :vec3 eye)
;the sun's view, lib/gpu/sun.inc
(definput :mat4 sun_lens)
;how far out from a face, along its normal, the sun's map is looked up,
;a pixel and a half of it, so a face slanted along the light does not
;fall into its own place in the map, stripes of shade that ripple as the
;sun moves
(definput :float sun_push 0.0)

(defattr :vec4 position)
(defattr :vec3 normal mark)

(defvarying :vec3 place facing marks)
(defvarying :float fade)
(defvarying :vec3 sun_at)

(defun main :vec4 ()
	(setq place (:xyz position) facing normal marks mark sun_at (:xyz (* sun_lens (vec4 (+ (:xyz position) (* normal sun_push)) 1.0)))
		fade (ease haze_near haze_far (length (- place eye))))
	(* lens position))
