;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Water, the water round the diver, a pixel shader. It goes with
; lib/gpu/shaders/sky_vertex.shader, at the back of the depth, and is
; drawn after the reef, so it is worked out only where it is seen.
;
; The way a pixel looks is made from the eye's forward, right and up
; and where on the frame it is. Looking up is the surface, its window
; of the sky and the sun, look.shader; every other way the water, dark
; down and deep, bright up and near the surface.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/water/look.shader")

(definput :vec3 forward right up)
(definput :vec2 spread)
(definput :vec3 eye)
(definput :float time murk open lamp)

(defvarying :vec2 screen)

(defun main :vec4 (:vec2 frag)
	(defq d (normalize (+ forward (* right (* (:x screen) (:x spread))) (* up (* (:y screen) (:y spread))))))
	;as lit as the eye is, little in the caves, and the lamp's glow down
	;its beam
	(vec4 (+ (water_seen eye d time murk open) (lamp_glow d forward lamp 1.0)) 1.0))
