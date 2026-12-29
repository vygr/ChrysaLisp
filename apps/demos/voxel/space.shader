;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, space round a world that does not go round: what is seen a way out
; of it, the stars, the sun and a planet with its weather and its air, as
; Fleet has them, lib/gpu/shaders/planet.shader. The planet's middle is
; given from the world, in its radii, so far off that the eye's own place in
; the world is no matter.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/space_sky_map.shader")
(import "lib/gpu/shaders/planet.shader")

(defconst sun_colour (vec3 1.0 0.94 0.84) deep (vec3 0.004 0.005 0.010))

;d the way, sun that to the sun, planet its middle, pole its north and
;meridian the way out at its longitude 0; the sizes of the sky's map and the
;planet's, pixels; its weather's clock and its three storms; and its air's
;colours, by a high sun and a low one
(defun space-at :vec3 (:vec3 d sun planet pole meridian :vec2 sky_pixels planet_pixels :float clock :vec4 storm0 storm1 storm2 :vec3 air_blue air_red)
	(defq t (planet_meet d planet))
	(when (> t 0.0)
		(defq n (normalize (- (* d t) planet)) thick (planet_haze n d air_blue))
		(return (+ (* (planet_face n d sun pole meridian planet_pixels planet_pixels clock storm0 storm1 storm2) (- 1.0 thick))
			(* (planet_air_lit n d sun air_blue air_red) thick))))
	(defq s (max (dot d sun) 0.0))
	(+ (sky-in d sky_pixels) deep (planet_rim d planet sun air_blue air_red)
		(* sun_colour (planet_sun_through sun planet)
			(+ (* 4.0 (pow s 4000.0)) (* 0.7 (pow s 300.0)) (* 0.12 (pow s 18.0))))))
