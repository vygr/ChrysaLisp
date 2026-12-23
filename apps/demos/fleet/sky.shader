;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the sky, a pixel shader. It goes with the library's
; sky_reversed_vertex.shader.
;
; Space's sky, deep space, its stars and the Pillars, the sky's map of
; space_sky_map.shader, and the sun where the time has it, hidden as
; it goes behind the planet, dimmed and reddened by its air as it sets;
; and the planet over it all, its air glowing round it,
; lib/gpu/shaders/planet.shader, its middle from the eye in its radii,
; its pole, and the way out at its longitude 0, as it spins, and its
; map, apps/demos/fleet/planet_bake.shader; its rings, if it has them,
; lib/gpu/shaders/planet_rings.shader; and the beanstalk over the
; planet and the sky, apps/demos/fleet/stalk.shader; all of it bent round
; the black hole bomb, apps/demos/fleet/hole_bend.shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/space_sky_map.shader")
(import "lib/gpu/shaders/planet.shader")
(import "lib/gpu/shaders/planet_rings.shader")
(import "apps/demos/fleet/stalk.shader")
(import "apps/demos/fleet/hole_bend.shader")

;the eye's ways, the way to the sun, and the planet
(definput :vec3 forward right up sun planet pole meridian)
;how wide and high the frame is at a distance of 1, and the sizes of the
;sky's map and the planet's, and its clouds', pixels
(definput :vec2 spread sky_pixels planet_pixels cloud_pixels)
;its air's colours, a high sun's and a low one's, black if it has none
(definput :vec3 air_blue air_red)
;its rings, from and to, where in the noise and how thick, 0 none, their
;colours, and how wide a pixel is at a distance of 1
(definput :vec4 ring)
(definput :vec3 ring_light ring_dark)
(definput :float ring_pixel)
;the clock of the planet's weather, 0 to 1 and round again
(definput :float cloud_clock)
;its three great storms, each a way out in its map's frame and its radius
(definput :vec4 storm0 storm1 storm2)
;the beanstalk, none if it is no width: its station from the eye, the way up it, how far it runs
;down to the ground and up to the station's top, and how wide it is and
;a pixel at a distance of 1, all in the planet's radii; and the clock of
;its beacons and climbers, seconds, and how fast a climber gets faster
;and slower at the ground's end and the station's, radii a second
;squared; the stretch of it its mesh draws, from and to, radii; and where
;on it its cars stop, how long between two and how long one stays,
;seconds, and how far down one is drawn itself, radii
(definput :vec3 stalk_at stalk_way)
(definput :vec2 stalk_span stalk_size)
(definput :float stalk_clock)
(definput :vec2 stalk_move stalk_hole)
(definput :vec4 stalk_lifts)
;the black hole bomb, the way to it and how wide its ring is seen
(definput :vec4 hole)

(defvarying :vec2 screen)

(defconst sun_colour (vec3 1.0 0.94 0.84) deep (vec3 0.004 0.005 0.010))

(defun main :vec4 (:vec2 frag)
	;the planet where the way meets it, hazed by its air toward its edge,
	;else the sky, deep space under all of it, the sun as much as it is seen
	;past the planet and as its air leaves it, and the air round the edge
	(defq d (hole_bend (normalize (+ forward (* (:x screen) (:x spread) right) (* (:y screen) (:y spread) up))) hole)
		t (planet_meet d planet) rings (ring_seen d planet sun pole ring ring_light ring_dark t ring_pixel))
	(defq stalk (vec4 0.0) lights (vec3 0.0))
	(if (> (:x stalk_size) 0.0)
		(setq stalk (stalk_seen d stalk_at stalk_way stalk_span stalk_size planet sun t stalk_hole air_blue air_red)
			lights (stalk_lights d stalk_at stalk_way stalk_span stalk_size planet sun t stalk_clock stalk_move stalk_hole stalk_lifts)))
	(when (> t 0.0)
		(defq n (normalize (- (* d t) planet)) haze (planet_haze n d air_blue))
		(return (vec4 (min (+ (mix (mix (+ (* (planet_face n d sun pole meridian planet_pixels cloud_pixels cloud_clock storm0 storm1 storm2) (ring_shade n sun pole ring) (- 1.0 haze)) (* (planet_air_lit n d sun air_blue air_red) haze)) (:xyz rings) (:w rings))
			(:xyz stalk) (:w stalk)) lights) (vec3 1.0)) 1.0)))
	(defq s (max (dot d sun) 0.0)
		colour (+ (sky-in d sky_pixels) deep (planet_rim d planet sun air_blue air_red)
			(* sun_colour (planet_sun_through sun planet)
				(+ (* 4.0 (pow s 4000.0)) (* 0.7 (pow s 300.0)) (* 0.12 (pow s 18.0))))))
	(vec4 (min (+ (mix (mix colour (:xyz rings) (:w rings)) (:xyz stalk) (:w stalk)) lights) (vec3 1.0)) 1.0))
