;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Robots, anything made of boxes, a pixel shader: its colour by what it is
; made of, ./course.inc's +skin, the joints of its panels and its stripes
; drawn by where on the face it is, lit by the day, lib/gpu/day.inc, in the
; shade the light's map has, and fading to the haze.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")
(import "lib/gpu/shaders/sun.shader")

;the way to the light and its colour, the haze, the sky above, and the eye
(definput :vec3 sun daylight haze above eye)
;how far off what is looked at is, the haze begins there, and how wide a pixel
;is there, metres, so a joint is never narrower than one, and fades far off
(definput :float eye_off pixel)
;the light's map, is it on, how many texels it is across and its bias
(definput :float sun_on sun_texels sun_bias)

(defvarying :vec3 place facing made sun_at)

(defconst skin_steel 1.0 skin_stripe 2.0 skin_stone 3.0 skin_coat 4.0 skin_ground 5.0 skin_earth 6.0
	deck_tint (vec3 0.56 0.57 0.58) steel_tint (vec3 0.30 0.35 0.42) stone_tint (vec3 0.45 0.38 0.31)
	coat_tint (vec3 0.86 0.36 0.08) ground_tint (vec3 0.20 0.25 0.20) earth_tint (vec3 0.34 0.29 0.25) stripe_dark (vec3 0.05 0.05 0.06) stripe_pale (vec3 0.90 0.68 0.08)
	haze_far 220.0 sun_strong 1.9 sky_strong 0.75 joint_least 0.015)

(defun skin-is :bool (:float skin which)
	(< (abs (- skin which)) 0.5))

;1 on a line every so far either way across a face, 0 off it
(defun joints :float (:vec2 at :float apart half)
	(defq near (* apart (- (vec2 0.5) (abs (- (fract (/ at apart)) (vec2 0.5))))))
	(- 1.0 (ease half (* 2.0 half) (min (:x near) (:y near)))))

(defun main :vec4 (:vec2 frag)
	(defq n (normalize facing) away (length (- eye place)) skin (:x made) at (:yz made)
		dot_wide (/ (* pixel away) eye_off) joint_half (max joint_least (* 0.6 dot_wide)) clear (clamp (- 1.3 (* 8.0 dot_wide)) 0.0 1.0) tint deck_tint joint 0.0)
	(cond
		((skin-is skin skin_steel) (setq tint steel_tint joint (joints at 1.0 joint_half)))
		((skin-is skin skin_stripe)
			(defq band (abs (- (fract (* 1.6 (+ (:x at) (:y at)))) 0.5)))
			(setq tint (mix stripe_dark stripe_pale (ease 0.23 0.27 band))))
		((skin-is skin skin_stone) (setq tint stone_tint))
		((skin-is skin skin_coat) (setq tint coat_tint))
		((skin-is skin skin_ground) (setq tint ground_tint joint (* 0.5 (joints at 4.0 (* 2.0 joint_half)))))
		((skin-is skin skin_earth) (setq tint earth_tint))
		(:t (setq joint (joints at 2.0 joint_half))))
	(defq reach (sun-reach sun_at n sun sun_on sun_texels sun_bias)
		round_light (* sky_strong (mix (* 0.5 haze) above (+ 0.5 (* 0.5 (:y n)))))
		light (+ round_light (* daylight (* sun_strong reach (max (dot n sun) 0.0))))
		col (* tint (- 1.0 (* 0.55 joint clear)) light))
	(vec4 (min (mix haze col (exp (/ (max 0.0 (- away eye_off)) (- 0.0 haze_far)))) (vec3 1.0)) 1.0))
