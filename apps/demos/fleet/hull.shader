;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the light on what is built, the beanstalk's and the station's,
; for a pixel shader to import, ./stalk_mesh.shader and
; ./station_lit.shader. Lit by the sun as much as the planet lets it
; through and the sun's maps, lib/gpu/sun.inc, the station's and the
; close one round the eye, lib/gpu/shaders/close.shader, let it reach,
; its glint,
; the planet's own light from below, wrapping round its sides, the
; planet filling half the sky, the nebula's, so it is never black, and
; the shots near it, lib/gpu/shaders/lights.shader; a face as shiny as it
; is a mirror, showing what is round it: the planet below, its land,
; sea, clouds and lights, lib/gpu/shaders/planet.shader, and the sky,
; the nebula and the stars, lib/gpu/shaders/space_sky_map.shader, as the
; sky shader has them, ./sky.shader. An imported file has no inputs:
; the pixel shader has them, and gives them:
;
;	(definput :vec3 sun planet_mid eye pole meridian)
;	(definput :float planet_size cloud_clock)
;	(definput :vec4 storm0 storm1 storm2)
;	(definput :vec2 sky_pixels planet_pixels cloud_pixels)
;	(definput :vec4 light0 light1 light2 light3 light4 light5 light6 light7)
;	(definput :vec3 hue0 hue1 hue2 hue3 hue4 hue5 hue6 hue7)
;	(definput :float lights_on sun_on sun_texels sun_bias close_texels close_bias)
;	...
;	(hull_light base flat n shine place sun_at close_at sun planet_mid eye planet_size
;		sun_on sun_texels sun_bias close_texels close_bias
;		(if (> shine 0.12) (hull_mirror flat place eye planet_mid planet_size sun pole meridian
;			sky_pixels planet_pixels cloud_pixels cloud_clock storm0 storm1 storm2) (vec3 0.0))
;		(if (> lights_on 0.0) (hull_shots place n light0 ... hue7) (vec3 0.0)))
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")
(import "lib/gpu/shaders/space_sky_map.shader")
(import "lib/gpu/shaders/planet.shader")
(import "lib/gpu/shaders/lights.shader")
(import "lib/gpu/shaders/sun.shader")
(import "lib/gpu/shaders/close.shader")

;how much of the sun, the way to it to_sun, is seen from a place, the
;planet's middle mid from it, radii: 0 behind the planet, 1 clear of it
(defun hull_sun_seen :float (:vec3 to_sun mid)
	(defq cc (dot mid mid) edge (sqrt (- 1.0 (/ 1.0 cc))) toward (/ (dot to_sun mid) (sqrt cc)))
	(- 1.0 (ease (- edge 0.008) (+ edge 0.008) toward)))

;what a mirror of face flat at a place p sees from the eye at: the eye's
;way off the face itself, flat, not bent by its bump, as a polished plate
;is, so what it shows stays still on it as the eye stays still, a look
;along the face turning a hair's tilt of a bump into a great swing of
;what is seen. The planet's face, hazed by its air, else the sky and the
;air round the planet's edge, the planet as the sky shader has it
(defun hull_mirror :vec3 (:vec3 flat p at mid :float size :vec3 to_sun up zero :vec2 sky_px map_px cloud_px
		:float weather :vec4 s0 s1 s2)
	(defq c (- mid (/ p size)) r (reflect (* (normalize (- at p)) -1.0) flat) t (planet_meet r c))
	(when (> t 0.0)
		(defq n (normalize (- (* r t) c)) haze (planet_haze n r))
		(return (+ (* (planet_face n r to_sun up zero map_px cloud_px weather s0 s1 s2) (- 1.0 haze))
			(* (planet_air_lit n r to_sun) haze))))
	(+ (sky-in r sky_px) (planet_rim r c to_sun)))

;the light of the shots, the nearest eight, on a place p of normal n
(defun hull_shots :vec3 (:vec3 p n :vec4 l0 l1 l2 l3 l4 l5 l6 l7 :vec3 h0 h1 h2 h3 h4 h5 h6 h7)
	(+ (lights-four l0 l1 l2 l3 h0 h1 h2 h3 p n) (lights-four l4 l5 l6 l7 h4 h5 h6 h7 p n)))

;the light on a face at a place p of a colour base, as shiny as shine, 1
;a mirror: its face's own normal flat, its normal n bent by its bump,
;where it is in the sun's maps, at and close_at; the way to the sun, the planet's
;middle, radii, the eye, the planet's radius, metres, the sun's map,
;what its mirror sees, (hull_mirror), and the shots' light, (hull_shots)
;how much of the sun reaches a place, p, in metres, at and close_at in
;the sun's maps, facing flat: the planet not between, nor anything in
;its maps, (close-reach)
(defun hull_sun :float (:vec3 flat p at close_at to_sun mid :float size on texels bias ctexels cbias)
	(* (hull_sun_seen to_sun (- mid (/ p size))) (close-reach at close_at flat to_sun on texels bias ctexels cbias)))

(defun hull_light :vec3 (:vec3 base flat n :float shine :vec3 p at close_at to_sun mid eye_at
		:float size on texels bias ctexels cbias :vec3 mirror shots)
	(defq c (- mid (/ p size)) down (normalize c)
		lit (* (max (dot n to_sun) 0.0) (hull_sun_seen to_sun c) (close-reach at close_at flat to_sun on texels bias ctexels cbias))
		view (normalize (- eye_at p)) glint (pow (max (dot n (normalize (+ to_sun view))) 0.0) (mix 40.0 600.0 shine))
		day (+ 0.2 (* 0.8 (ease 0.0 -0.5 (dot to_sun down))))
		fill (* (vec3 0.35 0.5 0.75) 0.5 (+ 0.45 (* 0.55 (dot n down))) day))
	(+ (* base (mix 1.0 0.25 shine) (+ (* (vec3 1.0 0.97 0.92) 1.5 lit) fill shots (vec3 0.06 0.06 0.08)))
		(* mirror shine 0.8)
		(* (vec3 1.0 0.97 0.92) glint (mix 0.3 3.0 shine) lit)))
