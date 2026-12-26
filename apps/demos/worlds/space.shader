;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, what is out of a window of a space station, for ./station.shader
; and the room it is in, ./station_room.shader: stars, and the planet it is
; over, the level's own, lib/gpu/planet.inc, its face, its air and its rings
; as lib/gpu/shaders/planet.shader and planet_rings.shader have them. No
; inputs: each of the two has those ./look.inc's (look-planet-vals) gives.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")
(import "lib/gpu/shaders/planet.shader")
(import "lib/gpu/shaders/planet_rings.shader")

;stars on a plane, one at most to a square, so big a part of it
(defun stars-at :vec3 (:vec2 at)
	(defq cell (floor at) own (lattice2 cell) p (- (fract at) (vec2 0.5) (* 0.6 (- (vec2 (lattice2 (+ cell (vec2 5.0 1.0))) (lattice2 (+ cell (vec2 2.0 9.0)))) (vec2 0.5))))
		bright (* (ease 0.55 1.0 own) (- 1.0 (ease 0.02 (+ 0.05 (* 0.08 (ease 0.9 1.0 own))) (length p)))))
	(* bright (mix (vec3 1.0 0.85 0.7) (vec3 0.75 0.87 1.0) (lattice2 (+ cell (vec2 8.0 3.0))))))

;what is seen of space through a plane under the eye, s so far off
;straight down: c the planet's middle from the eye, in its radii, down
;being out of the floor; the way to the sun; and all else as
;lib/gpu/shaders/planet.shader and planet_rings.shader say
(defun space-seen :vec3 (:vec2 s :vec3 c sun_way north noon :vec2 map_size cloud_size :vec3 high_air low_air :float weather :vec4 s0 s1 s2 rings :vec3 rings_light rings_dark)
	(defq d (normalize (vec3 (:x s) -1.0 (:y s))) t (planet_meet d c) seen (ring_seen d c sun_way north rings rings_light rings_dark t 0.002))
	(when (> t 0.0)
		(defq n (normalize (- (* d t) c)) haze (planet_haze n d high_air))
		(return (min (mix (+ (* (planet_face n d sun_way north noon map_size cloud_size weather s0 s1 s2) (ring_shade n sun_way north rings) (- 1.0 haze))
			(* (planet_air_lit n d sun_way high_air low_air) haze)) (:xyz seen) (:w seen)) (vec3 1.0))))
	(defq dust (* 0.5 (ease 0.45 0.9 (noise2 (* 2.3 s))) (noise2 (+ (* 5.0 s) (vec2 9.0)))))
	(min (mix (+ (stars-at (* 17.0 s)) (* 0.6 (stars-at (+ (* 31.0 s) (vec2 40.0)))) (* dust (vec3 0.1 0.05 0.16)) (planet_rim d c sun_way high_air low_air))
		(:xyz seen) (:w seen)) (vec3 1.0)))
