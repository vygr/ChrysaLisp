;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Trench, a wall turret, its base or its head, a pixel shader. It goes
; with part_shade_vertex.shader, the mesh of its field placed by its
; matrix. The sun reaches it where the trench's mouth lets it and the
; sun's map, lib/gpu/sun.inc, has nothing nearer the sun: what stands over
; it shades it, and its own head its base.
;
; Gunmetal, of its tone, lit as all the trench's metal is, ./trench.shader,
; the sky and the sun's glint seen in it; its muzzles hot after it fires,
; the hotter the more it has; its sensor's eye red, as bright as it is
; told, 0 for its base. A fighter, drawn by it too, is painted pale and
; given light of its own, so it is seen in the trench's shade.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/space_sky_map.shader")
(import "lib/gpu/shaders/sun.shader")
(import "lib/gpu/shaders/noise.shader")
(import "./trench.shader")

;the way to the sun here, in the world, its light, the nebula's way and
;light, the eye, the metal's tone; the sky's map's size and its turn; how
;hot its muzzles are, 0 to 1, how bright its sensor's eye, the light of
;its own, 0 for a turret, and the time
(definput :vec3 sun sun_light pillars_at pillars_light eye tone)
(definput :vec2 sky_pixels)
(definput :vec3 sky_x sky_y sky_z)
(definput :float heat glare own seconds)

;the sun's map: on or not, how many pixels across, and the bias, a
;pixel of it across, of its depth
(definput :float sun_on 0.0)
(definput :float sun_texels 1024.0)
(definput :float sun_bias 0.0002)

;what ./trench.shader is given: the ring's radius, the half width of the
;trench and of the ring's band; which beacons are out
(definput :float ring_radius half_wide band)
(definput :vec3 beacons_off)

(defvarying :vec3 place facing local sun_at)

(defconst hot (vec3 1.0 0.45 0.15) white_hot (vec3 1.0 0.9 0.7) eye_red (vec3 1.0 0.08 0.04))

(defun main :vec4 (:vec2 frag)
	(defq n (normalize facing) to_eye (normalize (- eye place)) face (max (dot n to_eye) 0.0)
		shade (sun-reach sun_at n sun sun_on sun_texels sun_bias)
		lit (* (mouth place sun ring_radius half_wide) shade)
		bounce (reflect (- to_eye) n)
		sky_way (+ (* sky_x (:x bounce)) (* sky_y (:y bounce)) (* sky_z (:z bounce)))
		seen (+ (* (sky-in sky_way sky_pixels) (leaves place bounce ring_radius half_wide band))
			(* sun_light (* lit 6.0 (pow (max (dot bounce sun) 0.0) 120.0))))
		light (metal_light place n sun (* sun_light shade) pillars_at pillars_light seconds ring_radius half_wide beacons_off)
		;the muzzles, the ends of the barrels, hot as it fires
		muzzle (* (- 1.0 (ease -0.85 -0.78 (:z local)))
			(- 1.0 (ease 0.1 0.13 (length (vec2 (- (abs (:x local)) 0.17) (:y local))))))
		colour (+ (* tone (+ light (vec3 own))) (* seen (+ 0.05 (* 0.25 (pow (- 1.0 face) 4.0))))))
	(setq colour (mix colour (mix hot white_hot heat) (* muzzle heat))
		;the sensor's eye over the barrels, red, brighter as it tracks
		colour (mix colour (* eye_red (+ 0.6 glare)) (* glare (- 1.0 (ease 0.1 0.13 (length (- local (vec3 0.0 0.3 -0.3))))))))
	(vec4 (min colour (vec3 1.0)) 1.0))
