;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Space, the sky, a pixel shader. It goes with the library's
; sky_vertex.shader.
;
; The way a pixel looks is made from the eye's forward, right and up
; and where on the frame it is. The sky is deep space, near black,
; the galaxy's band across it, and its stars, fixed in the sky as the
; eye turns. In one way of it the Pillars of Creation, the picture laid
; on the sky as a window of it is seen through, flat, and past its
; edges its nebula, thinning out into the dark, so it has no frame. In
; another the sun, its disc and the glow round it.
;
; The sky's map, one picture of all of the sky made once and kept,
; bake_sky.lisp, the nebula, the Pillars and the stars, sky_map.shader,
; as a visitor and a buoy see it in their metal.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/space/sky_map.shader")

;the eye's ways, how wide and high the frame is at a distance of 1, and
;the way to the sun
(definput :vec3 forward right up)
(definput :vec2 spread)
(definput :vec3 sun)
;the size of the sky's map, pixels
(definput :vec2 sky_pixels)

(defvarying :vec2 screen)

(defconst sun_colour (vec3 1.0 0.94 0.84))
(defconst deep (vec3 0.004 0.005 0.010))

(defun main :vec4 (:vec2 frag)
	;the sky, deep space under all of it, and the sun
	(defq d (normalize (+ forward (* (:x screen) (:x spread) right) (* (:y screen) (:y spread) up)))
		colour (+ (sky-in d sky_pixels) deep)
		s (max (dot d sun) 0.0))
	(vec4 (min (+ colour (* sun_colour (+ (* 4.0 (pow s 4000.0)) (* 0.7 (pow s 300.0)) (* 0.12 (pow s 18.0)))))
		(vec3 1.0)) 1.0))
