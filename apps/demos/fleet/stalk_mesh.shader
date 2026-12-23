;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the beanstalk near the eye, a pixel shader for
; ./part_shade_vertex.shader and a six sided tube,
; (bolt-verts 6), a unit round. Each of its six faces the face of
; ./stalk_bake.shader, kept by ./bake_stalk.lisp, its bump and its
; paint read filtered: at the corner of its climbers' track the linear
; motor's rails and coils, plates, a bundle of pipes, and at the other
; corner the seam, glowing here; mirrored face by face, so the tracks
; are at three corners and the seams at the other three, and turned end
; for end now and then along it, so it repeats less. Every 300 m a
; collar round it, a beacon blinking on it. Lit as all that is built is,
; ./hull.shader: the sun, the planet's own light, the shots near it, the
; station's shade by the sun's map, the plates polished to a mirror, and
; the rails and pipes a little, showing the planet and the sky.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/hull.shader")

;the way to the sun, the way up the stalk, the planet's middle, radii,
;from where the world starts, the station, and the eye, metres
(definput :vec3 sun stalk_way planet_mid eye)
;the planet's radius, metres, and the clock, seconds
(definput :float planet_size clock)
;the planet as the sky shader has it: its pole, the way out at its
;longitude 0, the clock of its weather, its three great storms, and the
;sizes of its maps and the sky's, pixels
(definput :vec3 pole meridian)
;its air's colours, a high sun's and a low one's, black if it has none
(definput :vec3 air_blue air_red)
(definput :float cloud_clock)
(definput :vec4 storm0 storm1 storm2)
(definput :vec2 sky_pixels planet_pixels cloud_pixels)
;the shots' lights, the nearest eight, lib/gpu/lights.inc, and are any on
(definput :vec4 light0 light1 light2 light3 light4 light5 light6 light7)
(definput :vec3 hue0 hue1 hue2 hue3 hue4 hue5 hue6 hue7)
(definput :float lights_on)
;the sun's map: is it on, how many pixels across, and how much nearer
;the sun a place may be found than it is; the close map's
(definput :float sun_on sun_texels sun_bias close_texels close_bias)

;the face: its bump, the slopes across and along, 1/2 flat, and how
;shiny, and its paint
(deftexture stalk_bump :mip)
(deftexture stalk_paint :mip)

(defvarying :vec3 place facing local sun_at close_at)

;the seams' glow, the collars and their beacons; how far apart the
;collars are and how long each is, metres; a face's width and length,
;metres, the stalk 40 m across; the slope that is the full red or green
(defconst seam (vec3 0.25 0.85 1.0) collar (vec3 0.42 0.42 0.44) beacon (vec3 1.0 0.12 0.08)
	collar_apart 300.0 collar_long 4.0 face 20.0 face_long 40.0 slope_most 3.0 third "1.0471976")

(defun main :vec4 (:vec2 frag)
	;where on the stalk: how far round, which face and how far across it,
	;how far from the nearest corner, metres, which corner that is, and
	;how far along from the station
	(defq a (atan2 (* -1.0 (:y local)) (:x local)) f (/ (+ a "6.2831853") third)
		across (fract f) corner (* face (min across (- 1.0 across)))
		k (floor (+ f 0.5)) track (if (> (fract (* k 0.5)) 0.25) 1.0 0.0)
		along (dot place stalk_way) ring (abs (- along (* collar_apart (floor (+ (/ along collar_apart) 0.5)))))
		on_collar (ease (* 0.5 collar_long) (- (* 0.5 collar_long) 0.4) ring)
		;the face: across from its track's corner, mirrored on every other
		;face, and along, turned end for end on some lengths of it
		odd (if (> (fract (* (floor f) 0.5)) 0.25) 1.0 0.0)
		tile (floor (/ along face_long)) flip (if (> (fract (* tile 0.618)) 0.5) 1.0 0.0)
		u (mix (- 1.0 across) across odd) v (mix (fract (/ along face_long)) (- 1.0 (fract (/ along face_long))) flip)
		bump (texture stalk_bump (vec2 u v)) paint (:xyz (texture stalk_paint (vec2 u v)))
		;the face bent by its slopes, across round the stalk and along it
		n0 (normalize facing) round (normalize (cross n0 stalk_way))
		tu (* round (- (* 2.0 odd) 1.0)) tv (* stalk_way (- 1.0 (* 2.0 flip)))
		slope (* (- (:xy bump) (vec2 0.5)) (* 2.0 slope_most))
		n (normalize (- n0 (* tu (:x slope)) (* tv (:y slope))))
		shine (* (:z bump) (- 1.0 on_collar))
		base (mix paint collar on_collar)
		sunny (hull_sun n0 place sun_at close_at sun planet_mid planet_size sun_on sun_texels sun_bias close_texels close_bias)
		;its light, as all that is built is lit
		colour (+ (hull_light base n shine place sun planet_mid eye planet_size
				sunny
				(if (> shine 0.12) (hull_mirror n0 place eye planet_mid planet_size sun pole meridian
					sky_pixels planet_pixels cloud_pixels cloud_clock storm0 storm1 storm2 air_blue air_red) (vec3 0.0))
				(if (> lights_on 0.0) (hull_shots place n light0 light1 light2 light3 light4 light5 light6 light7
					hue0 hue1 hue2 hue3 hue4 hue5 hue6 hue7) (vec3 0.0)))
			;the glowing seams, on the corners with no track
			(* seam (- 1.0 track) (ease 0.5 0.15 corner) (- 1.0 on_collar))
			;a beacon on each collar, round the first corner, blinking
			(* beacon on_collar (ease 1.5 0.5 (* face (min (- f (* 6.0 (floor (/ f 6.0)))) (- 6.0 (- f (* 6.0 (floor (/ f 6.0)))))))) 3.0
				(ease 0.5 0.0 (fract (+ (/ clock 1.5) (/ along 1234.5)))))))
	(vec4 (min colour (vec3 1.0)) 1.0))
