;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The droid, its pixel shader: paint worn through to the metal, most at the
; edges, rust round each worn place, dents, dirt from the ground up, rubber,
; bare steel that has the sky in it, and an eye that is lit from inside.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")
(import "lib/gpu/shaders/sun.shader")
(import "lib/gpu/shaders/lamps.shader")
(import "lib/gpu/shaders/beacon.shader")
(import "lib/gpu/shaders/lights.shader")

(definput :vec3 sun daylight haze above eye)
(definput :float eye_off pixel)
(definput :float sun_on sun_texels sun_bias)

;the lamps that light it, how much they are on
(definput :float lamps_on)
;the lights of the squad, two each, lib/gpu/shaders/beacon.shader: that in a
;head, and the beacon on a back
(definput :vec4 ray0 ray1 ray2 ray3 ray4 ray5 ray6 ray7 ray8 ray9 ray10 ray11
	ray12 ray13 ray14 ray15 ray16 ray17 ray18 ray19 ray20 ray21 ray22 ray23)
(definput :vec3 ray_way0 ray_way1 ray_way2 ray_way3 ray_way4 ray_way5 ray_way6 ray_way7 ray_way8 ray_way9 ray_way10 ray_way11
	ray_way12 ray_way13 ray_way14 ray_way15 ray_way16 ray_way17 ray_way18 ray_way19 ray_way20 ray_way21 ray_way22 ray_way23
	ray_tone0 ray_tone1 ray_tone2 ray_tone3 ray_tone4 ray_tone5 ray_tone6 ray_tone7 ray_tone8 ray_tone9 ray_tone10 ray_tone11
	ray_tone12 ray_tone13 ray_tone14 ray_tone15 ray_tone16 ray_tone17 ray_tone18 ray_tone19 ray_tone20 ray_tone21 ray_tone22 ray_tone23)

;the lights that come and go, bolts, motors, fires and blasts, the nearest
;eight, lib/gpu/shaders/lights.shader, and how far off one is half as bright
(definput :vec4 light0 light1 light2 light3 light4 light5 light6 light7)
(definput :vec3 hue0 hue1 hue2 hue3 hue4 hue5 hue6 hue7)
(definput :float lights_on light_far)

;where it is on its part, what it is made of, how worn, and which part, and the
;way its part looks
(defvarying :vec3 place facing made sun_at stood ahead)
(defvarying :vec4 lamp0 lamp1 lamp2 lamp3)
(defvarying :vec3 tone0 tone1 tone2 tone3)
(defvarying :vec3 coat_tint)
;how its eye glows, and how wide it is
(defvarying :vec4 eye_look)

;its own paint, what is lit in its eye, and how wide the glass of that is

(defconst hide_coat 0.0 hide_pale 1.0 hide_steel 2.0 hide_rubber 3.0 hide_chrome 4.0 hide_eye 5.0 hide_stripe 6.0 hide_lamp 7.0 hide_stencil 8.0 hide_beacon 9.0
	pale_tint (vec3 0.70 0.66 0.54) steel_tint (vec3 0.42 0.43 0.45) rubber_tint (vec3 0.045 0.045 0.05)
	chrome_tint (vec3 0.80 0.82 0.85) stripe_dark (vec3 0.05 0.05 0.06) stripe_pale (vec3 0.90 0.68 0.08) rust_tint (vec3 0.27 0.12 0.05) dirt_tint (vec3 0.23 0.19 0.14)
	lamp_glow (vec3 1.8 0.25 0.10) land_seen (vec3 0.30 0.32 0.33)
	haze_far 220.0 sun_strong 1.35 sky_strong 0.75)

(defun hide-is :bool (:float skin which)
	(< (abs (- skin which)) 0.5))

(defun main :vec4 (:vec2 frag)
	(defq away (length (- eye place)) d (/ (- place eye) away) skin (:x made) dot_wide (/ (* pixel away) eye_off)
		;the small grain goes as a pixel covers it
		own (+ stood (vec3 (* 3.7 (:z made)))) near (clamp (- 1.4 (* dot_wide 60.0)) 0.0 1.0)
		rough (+ (* 0.60 (noise3 (* own 14.0))) (* 0.40 (noise3 (* own 47.0)))) grain (mix 0.5 (noise3 (* own 70.0)) near)
		;knocked about: its way out off by a little here and there
		dent (- (vec3 (noise3 (* own 9.0)) (noise3 (+ (* own 9.0) (vec3 17.0))) (noise3 (+ (* own 9.0) (vec3 41.0)))) (vec3 0.5))
		painted (or (hide-is skin hide_coat) (hide-is skin hide_pale) (hide-is skin hide_stripe) (hide-is skin hide_stencil))
		tint steel_tint metal 0.0 gloss 24.0 shine 0.25 glow (vec3 0.0) n (normalize facing))
	(if (or painted (hide-is skin hide_steel)) (setq n (normalize (+ n (* 0.16 dent)))))
	(cond
		(painted
			(cond
				((hide-is skin hide_coat) (setq tint coat_tint))
				((hide-is skin hide_pale) (setq tint pale_tint))
				((hide-is skin hide_stencil) (setq tint stripe_dark))
				(:t (setq tint (mix stripe_dark stripe_pale (ease 0.23 0.27 (abs (- (fract (* 11.0 (+ (:x stood) (:y stood) (:z stood)))) 0.5)))))))
			(defq worn (+ (* 0.5 (:y made)) (* 0.8 rough) (* 0.2 grain)) bare (ease 0.71 0.75 worn) rust (* (ease 0.60 0.73 worn) (- 1.0 bare)))
			(setq tint (mix (mix (* tint (+ 0.80 (* 0.35 grain))) rust_tint (* 0.6 rust)) (* steel_tint (+ 0.7 (* 0.5 grain))) bare)
				metal (* 0.8 bare)))
		((hide-is skin hide_steel) (setq tint (mix (* steel_tint (+ 0.70 (* 0.5 grain))) rust_tint (* 0.55 (ease 0.56 0.78 rough))) metal (- 0.75 (* 0.6 (ease 0.56 0.78 rough)))))
		((hide-is skin hide_rubber) (setq tint (* rubber_tint (+ 0.7 (* 0.6 grain))) shine 0.06 gloss 8.0))
		((hide-is skin hide_chrome) (setq tint chrome_tint metal 1.0 gloss 90.0 shine 0.9))
		((hide-is skin hide_eye)
			;a dark glass, a ring lit in it, brighter spokes round it, and a
			;pupil, all behind the glass
			(defq off (/ (:xy stood) (vec2 (:w eye_look))) far (length off) round (atan2 (:y off) (:x off))
				ring (* (ease 0.30 0.38 far) (- 1.0 (ease 0.62 0.74 far))) spoke (+ 0.75 (* 0.25 (sin (* round 18.0)))))
			(setq tint (vec3 0.02 0.03 0.04) metal 0.25 gloss 140.0 shine 1.6
				glow (* (:xyz eye_look) (+ (* ring spoke) (* 0.10 (- 1.0 far)) (* 0.9 (- 1.0 (ease 0.05 0.11 far)))))))
		;its lamp, flaring as it comes round to the eye
		((hide-is skin hide_beacon) (setq tint (* 0.4 beacon_colour) gloss 60.0 shine 0.5
			glow (* 1.6 (beacon-lamp beacon_colour n (- d) (pow (max (- (dot (normalize ahead) d)) 0.0) 12.0)))))
		(:t (setq tint (vec3 0.25 0.05 0.03) glow (* lamp_glow (+ 0.55 (* 0.45 (max 0.0 (- (dot n d)))))) gloss 60.0 shine 0.5)))
	;the dust of the course, on the parts that go near it
	(when (not (or (hide-is skin hide_eye) (hide-is skin hide_lamp) (hide-is skin hide_beacon)))
		(defq dusty (* (if (> (:z made) 2.5) 0.75 0.30) (ease 0.02 -0.16 (:y stood)) (ease 0.25 0.65 rough)))
		(setq tint (mix tint dirt_tint dusty) metal (* metal (- 1.0 dusty)) shine (* shine (- 1.0 (* 0.8 dusty)))))
	(defq on (max 0.0 (- (dot n d))) r (reflect d n) edge (pow (- 1.0 on) 5.0) reach (sun-reach sun_at n sun sun_on sun_texels sun_bias)
		seen (mix (* land_seen (+ daylight (* 0.35 lamps_on))) (mix haze above (clamp (:y r) 0.0 1.0)) (ease -0.15 0.15 (:y r)))
		round_light (* sky_strong (mix (* 0.5 haze) above (+ 0.5 (* 0.5 (:y n))))) light (+ round_light (* daylight (* sun_strong reach (max (dot n sun) 0.0))))
		by_lamps (if (> lamps_on 0.0) (* lamps_on (lamps-four lamp0 lamp1 lamp2 lamp3 tone0 tone1 tone2 tone3 place n)) (vec3 0.0))
		by_rays (+ (beacons-four ray0 ray1 ray2 ray3 ray_way0 ray_way1 ray_way2 ray_way3 ray_tone0 ray_tone1 ray_tone2 ray_tone3 place n)
			(beacons-four ray4 ray5 ray6 ray7 ray_way4 ray_way5 ray_way6 ray_way7 ray_tone4 ray_tone5 ray_tone6 ray_tone7 place n)
			(beacons-four ray8 ray9 ray10 ray11 ray_way8 ray_way9 ray_way10 ray_way11 ray_tone8 ray_tone9 ray_tone10 ray_tone11 place n)
			(beacons-four ray12 ray13 ray14 ray15 ray_way12 ray_way13 ray_way14 ray_way15 ray_tone12 ray_tone13 ray_tone14 ray_tone15 place n)
			(beacons-four ray16 ray17 ray18 ray19 ray_way16 ray_way17 ray_way18 ray_way19 ray_tone16 ray_tone17 ray_tone18 ray_tone19 place n)
			(beacons-four ray20 ray21 ray22 ray23 ray_way20 ray_way21 ray_way22 ray_way23 ray_tone20 ray_tone21 ray_tone22 ray_tone23 place n))
		by_lights (if (> lights_on 0.0) (+ (lights-within light0 light1 light2 light3 hue0 hue1 hue2 hue3 place n light_far)
			(lights-within light4 light5 light6 light7 hue4 hue5 hue6 hue7 place n light_far)) (vec3 0.0))
		glint (* reach shine (pow (max (dot r sun) 0.0) gloss) (ease 0.0 0.1 (dot n sun)))
		col (+ (* tint (+ light by_lamps by_rays by_lights) (- 1.0 (* 0.75 metal))) (* seen (mix tint (vec3 1.0) edge) (+ metal (* edge 0.35 (min 1.0 (* 2.0 shine))))) (* daylight glint) glow))
	(vec4 (min (mix haze col (exp (/ (max 0.0 (- away eye_off)) (- 0.0 haze_far)))) (vec3 1.0)) 1.0))
