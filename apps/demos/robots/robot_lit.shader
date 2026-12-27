;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Robots, anything made of boxes, a pixel shader: its colour by what it is
; made of, ./course.inc's +skin, the joints of its panels and its stripes
; drawn by where on the face it is, lit by the day, lib/gpu/day.inc, in the
; shade the light's map has, by night by the lamps near it, and fading to the
; haze.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")
(import "lib/gpu/shaders/sun.shader")
(import "lib/gpu/shaders/lamps.shader")
(import "lib/gpu/shaders/beacon.shader")
(import "lib/gpu/shaders/lights.shader")

;the way to the light and its colour, the haze, the sky above, and the eye
(definput :vec3 sun daylight haze above eye)
;how far off what is looked at is, the haze begins there, and how wide a pixel
;is there, metres, so a joint is never narrower than one, and fades far off
(definput :float eye_off pixel)
;the light's map, is it on, how many texels it is across and its bias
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

(defvarying :vec3 place facing made sun_at along_u)
(defvarying :vec4 lamp0 lamp1 lamp2 lamp3)
(defvarying :vec3 tone0 tone1 tone2 tone3)

(defconst skin_steel 1.0 skin_stripe 2.0 skin_stone 3.0 skin_ground 4.0 skin_earth 5.0 skin_pole 6.0 skin_glow 7.0 skin_ours 8.0 skin_theirs 9.0 skin_charge 10.0
	ours_tint (vec3 0.10 0.34 0.80) theirs_tint (vec3 0.72 0.12 0.08) side_glow 0.8 charge_tint (vec3 0.15 0.95 0.30)
	deck_tint (vec3 0.56 0.57 0.58) steel_tint (vec3 0.30 0.35 0.42) stone_tint (vec3 0.45 0.38 0.31)
	ground_tint (vec3 0.20 0.25 0.20) earth_tint (vec3 0.34 0.29 0.25) stripe_dark (vec3 0.05 0.05 0.06) stripe_pale (vec3 0.90 0.68 0.08)
	pole_tint (vec3 0.16 0.17 0.19) glow_tint (vec3 0.85 0.83 0.76) glow_lit (vec3 1.6 1.35 0.9) stripe_glow 0.22
	haze_far 220.0 sun_strong 1.35 sky_strong 0.75 joint_least 0.015)

(defun skin-is :bool (:float skin which)
	(< (abs (- skin which)) 0.5))

;how much on a line every so far either way across a face a place is, 1 to
;0: least half how wide a line is, and foot how much of the face a pixel
;covers each way. A line is never narrower than a pixel, and fades as a
;pixel covers more of the face, so none breaks up into dots
(defun joints :float (:vec2 at foot :float apart least)
	(defq near (* apart (- (vec2 0.5) (abs (- (fract (/ at apart)) (vec2 0.5))))) half (max (vec2 least) (* 0.6 foot))
		clear (clamp (- (vec2 1.3) (* 16.0 (/ foot (vec2 apart)))) (vec2 0.0) (vec2 1.0)))
	(max (* (:x clear) (- 1.0 (ease (:x half) (* 2.0 (:x half)) (:x near))))
		(* (:y clear) (- 1.0 (ease (:y half) (* 2.0 (:y half)) (:y near))))))

(defun main :vec4 (:vec2 frag)
	(defq n (normalize facing) away (length (- eye place)) skin (:x made) at (:yz made)
		dot_wide (/ (* pixel away) eye_off)
		;a pixel of a face seen slantwise covers more of it, the way it slants
		look (/ (- eye place) away) edge_on (max (abs (dot look n)) 0.02) u (normalize along_u)
		slant (/ (vec2 (dot look u) (dot look (cross n u))) edge_on) foot (* dot_wide (sqrt (+ (vec2 1.0) (* slant slant))))
		tint deck_tint joint 0.0 own (vec3 0.0))
	(cond
		((skin-is skin skin_steel) (setq tint steel_tint joint (joints at foot 1.0 joint_least)))
		((skin-is skin skin_stripe)
			(defq band (abs (- (fract (* 1.6 (+ (:x at) (:y at)))) 0.5)))
			(setq band (ease 0.23 0.27 band) tint (mix stripe_dark stripe_pale band) own (* stripe_glow band stripe_pale)))
		((skin-is skin skin_stone) (setq tint stone_tint))
		((skin-is skin skin_ground) (setq tint ground_tint joint (* 0.5 (joints at foot 4.0 (* 2.0 joint_least)))))
		((skin-is skin skin_earth) (setq tint earth_tint))
		((skin-is skin skin_pole) (setq tint pole_tint))
		((skin-is skin skin_glow) (setq tint glow_tint own glow_lit))
		((skin-is skin skin_ours) (setq tint ours_tint own (* side_glow ours_tint)))
		((skin-is skin skin_theirs) (setq tint theirs_tint own (* side_glow theirs_tint)))
		((skin-is skin skin_charge) (setq tint charge_tint own charge_tint))
		(:t (setq joint (joints at foot 2.0 joint_least))))
	(defq reach (sun-reach sun_at n sun sun_on sun_texels sun_bias)
		round_light (* sky_strong (mix (* 0.5 haze) above (+ 0.5 (* 0.5 (:y n)))))
		light (+ round_light (* daylight (* sun_strong reach (max (dot n sun) 0.0)))))
	(setq light (+ light
		(beacons-four ray0 ray1 ray2 ray3 ray_way0 ray_way1 ray_way2 ray_way3 ray_tone0 ray_tone1 ray_tone2 ray_tone3 place n)
		(beacons-four ray4 ray5 ray6 ray7 ray_way4 ray_way5 ray_way6 ray_way7 ray_tone4 ray_tone5 ray_tone6 ray_tone7 place n)
		(beacons-four ray8 ray9 ray10 ray11 ray_way8 ray_way9 ray_way10 ray_way11 ray_tone8 ray_tone9 ray_tone10 ray_tone11 place n)
		(beacons-four ray12 ray13 ray14 ray15 ray_way12 ray_way13 ray_way14 ray_way15 ray_tone12 ray_tone13 ray_tone14 ray_tone15 place n)
		(beacons-four ray16 ray17 ray18 ray19 ray_way16 ray_way17 ray_way18 ray_way19 ray_tone16 ray_tone17 ray_tone18 ray_tone19 place n)
		(beacons-four ray20 ray21 ray22 ray23 ray_way20 ray_way21 ray_way22 ray_way23 ray_tone20 ray_tone21 ray_tone22 ray_tone23 place n)))
	(if (> lights_on 0.0) (setq light (+ light
		(lights-within light0 light1 light2 light3 hue0 hue1 hue2 hue3 place n light_far)
		(lights-within light4 light5 light6 light7 hue4 hue5 hue6 hue7 place n light_far))))
	(if (> lamps_on 0.0) (setq light (+ light (* lamps_on (lamps-four lamp0 lamp1 lamp2 lamp3 tone0 tone1 tone2 tone3 place n)))))
	;what is lit from inside, and stripes that glow as the night comes
	(defq col (+ (* tint (- 1.0 (* 0.55 joint)) light) (* lamps_on own)))
	(vec4 (min (mix haze col (exp (/ (max 0.0 (- away eye_off)) (- 0.0 haze_far)))) (vec3 1.0)) 1.0))
