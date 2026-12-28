;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, a meadow, a theme's pixel shader, ./theme.shader: walls of straw,
; baled and tied, on long grass that the wind goes over, with daisies,
; poppies and cornflowers in it. In the dark world the moon is on it and
; there are fireflies.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./theme.shader")

;what every shader of a level is given, ./look.inc's: the way to the light,
;its colour, the light from all round, the eye; the ball, its place and how
;big it is; the fade, how much there is of what is drawn, is that only as
;far as the dark world is come, 1, over another theme's light one, and how
;lit the level is, ./theme.shader; and the light's map
(definput :vec3 sun sun_light sky_light eye)
(definput :vec4 ball)
(definput :float phase dark_from dark_to cover only_dark lit_up)
(definput :float sun_on sun_texels sun_bias seconds)
;the lamps there are, how far east and south each is, four and four, how
;high they all are, and their light, ./theme.shader's (lamps-at)
(definput :vec4 lamps_x lamps_z more_x more_z)
(definput :float lamps_y)
(definput :vec3 lamp_light)

(defvarying :vec3 place facing local skin sun_at)

(defconst blade (vec3 0.42 0.66 0.16) blade_deep (vec3 0.06 0.17 0.03) blade_dry (vec3 0.72 0.7 0.3)
	blade_night (vec3 0.13 0.3 0.33) blade_night_deep (vec3 0.012 0.04 0.07)
	straw (vec3 1.0 0.79 0.36) straw_deep (vec3 0.42 0.26 0.07) straw_night (vec3 0.36 0.37 0.42) straw_night_deep (vec3 0.07 0.07 0.11)
	twine (vec3 0.75 0.2 0.12) firefly (vec3 1.3 1.5 0.3) earth (vec3 0.3 0.19 0.1) earth_night (vec3 0.06 0.06 0.1))

;where on a picture a place is, by whichever way its face looks
(defun over-it :vec2 (:vec3 at n)
	(if (> (abs (:y n)) 0.6) (:xz at) (if (> (abs (:x n)) (abs (:z n))) (:zy at) (:xy at))))

;a face's normal, leant as a picture has it
(defun leant :vec3 (:vec3 n :vec4 w :float much)
	(defq x (* much (- (:x w) 0.5)) y (* much (- (:y w) 0.5)))
	(normalize (+ n (if (> (abs (:y n)) 0.6) (vec3 x 0.0 y) (if (> (abs (:x n)) (abs (:z n))) (vec3 0.0 y x) (vec3 x y 0.0))))))

;a flower, if a cell of a lattice has one: its colour, and how much of it is
;there
(defun flower :vec4 (:vec2 at)
	(defq i (floor at) own (lattice2 i) p (- at i (vec2 (+ 0.3 (* 0.4 (lattice2 (+ i (vec2 17.0 5.0))))) (+ 0.3 (* 0.4 (lattice2 (+ i (vec2 3.0 41.0)))))))
		far (length p) kind (lattice2 (+ i (vec2 29.0 11.0))) petal (abs (- (fract (+ kind (* 1.2732 (+ (atan2 (:y p) (:x p)) 3.1416)))) 0.5)) edge (- 0.27 (* 0.12 petal))
		colour (vec3 0.97 0.97 0.92))
	(if (> kind 0.5) (setq colour (vec3 0.95 0.14 0.07)))
	(if (> kind 0.75) (setq colour (vec3 0.3 0.4 0.98)))
	(vec4 (mix (if (> kind 0.5) (vec3 0.08 0.05 0.1) (vec3 1.0 0.75 0.1)) colour (ease 0.07 0.1 far))
		(if (> own 0.78) (- 1.0 (ease (- edge 0.03) edge far)) 0.0)))

(defun main :vec4 (:vec2 frag)
	;the light from all round, and from the lamps near, less of that in
	;what shines
	(defq near_light (* lamp_light (+ (lamps-at lamps_x lamps_z lamps_y place (normalize facing)) (lamps-at more_x more_z lamps_y place (normalize facing)))) sky (+ sky_light near_light) shone (+ sky_light (* 0.25 near_light)))
	(defq n (normalize facing) dark (dark-at (length (- (:xz place) (:xz ball))) phase dark_from dark_to) shown (* cover (mix 1.0 dark only_dark))
		to_eye (normalize (- eye place)) reach (sun-part sun_at n sun sun_on sun_texels sun_bias) at (over-it local n)
		tint (vec3 0.0) bent n shine 0.04 gloss 12.0 own_light (vec3 0.0))
	(cond
		((is-kind (:x skin) +skin_floor)
			;the wind goes over it in long waves, that are seen as the light on
			;it changes: the grass stays where it is, and only a flower nods
			(defq wave (noise2 (+ (* at (vec2 0.55 0.3)) (vec2 (* -0.7 seconds) (* 0.2 seconds)))) gust (ease 0.45 0.8 wave)
				bend (+ at (* 0.09 (vec2 (noise2 (* at 3.1)) (noise2 (+ (vec2 4.0 8.0) (* at 2.7))))))
				a (noise2 (vec2 (* 34.0 (dot bend (vec2 0.92 0.39))) (* 7.0 (dot bend (vec2 -0.39 0.92))))) b (noise2 (vec2 (* 29.0 (dot bend (vec2 0.57 -0.82))) (* 6.0 (dot bend (vec2 0.82 0.57)))))
				high (clamp (- (* 1.5 (mix (max a b) (* 0.5 (+ a b)) 0.35)) 0.3) 0.0 1.0) dry (* 0.45 (ease 0.5 0.85 (noise2 (* at 0.9)))) f (flower (* 1.9 (+ at (* 0.012 gust (vec2 (sin (* 5.0 seconds)) 0.5))))))
			(setq bent (normalize (+ n (* 0.8 (vec3 (- a 0.5 (* 0.35 gust)) 0.0 (- b 0.5)))))
				tint (* (+ 0.86 (* 0.28 gust)) (mix (mix blade_deep (mix blade blade_dry dry) high) (mix blade_night_deep blade_night high) dark))
				tint (mix tint (* (:xyz f) (mix 1.0 0.35 dark)) (:w f)))
			(when (> dark 0.01)
				(defq i (floor (* at 0.7)) own (lattice2 (+ i (vec2 5.0 23.0))) p (- (* at 0.7) i (vec2 (+ 0.5 (* 0.3 (sin (+ (* 0.7 seconds) (* 40.0 own))))) (+ 0.5 (* 0.3 (cos (+ (* 0.5 seconds) (* 70.0 own)))))))
					far (length p) on (* (if (> own 0.45) 1.0 0.0) (ease 0.1 0.8 (sin (+ (* 1.7 seconds) (* 90.0 own))))))
				(setq own_light (* firefly dark on (+ (- 1.0 (ease 0.015 0.035 far)) (* 0.22 (- 1.0 (ease 0.0 0.25 far))))))))
		((is-kind (:x skin) +skin_pit)
			(defq q (vec2 (+ (:x local) (:z local)) (:y local)) clod (+ (* 0.6 (noise2 (* q 7.0))) (* 0.4 (noise2 (* q 23.0)))) root (ease 0.8 0.9 (noise2 (* q (vec2 14.0 2.0)))))
			(return (vec4 (min (* lit_up (lit (* (+ 0.5 (* 0.9 clod) (* 0.6 root)) (mix earth earth_night dark)) n to_eye sun sun_light (* sky 1.15 (down-dim (:y local))) reach 1.0 0.03 10.0)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_steel)
			(return (vec4 (min (* lit_up (+ (seam-at local n skin) (metal steel_tint n to_eye sun sun_light shone reach))) (vec3 1.0)) shown)))
		((kind-from (:x skin) +skin_silver)
			(return (vec4 (min (* lit_up (metal (if (is-kind (:x skin) +skin_gold) gold_tint silver_tint) n to_eye sun sun_light shone reach)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_ground)
			(defq a (noise2 (vec2 (* 21.0 (dot at (vec2 0.92 0.39))) (* 6.0 (dot at (vec2 -0.39 0.92))))) b (noise2 (* at 1.3)))
			(setq tint (* (+ 0.6 (* 0.5 b)) (mix (mix blade_deep blade a) (mix blade_night_deep blade_night a) dark))))
		(:t ;bales, one to a cell, tied twice round, the straw along them
			(defq over (> (abs (:y n)) 0.6) east (< (:z skin) 0.5) run (if over (if east (:x local) (:z local)) (:x at)) off (if over (if east (:z local) (:x local)) (:y at))
				a (noise2 (vec2 (* 9.0 run) (* 70.0 off))) b (noise2 (vec2 (+ 5.0 (* 23.0 run)) (* 41.0 off))) g (clamp (+ (* 0.75 a) (* 0.5 b) -0.12) 0.0 1.0)
				cell_off (abs (- (fract run) 0.5)) gap (ease 0.46 0.5 cell_off) tie (- 1.0 (ease 0.012 0.022 (abs (- cell_off 0.24)))))
			(setq bent (normalize (+ n (* 0.5 (vec3 (- a 0.5) (- b 0.5) (- b a)))))
				tint (* (- 1.0 (* 0.7 gap)) (mix (mix straw_deep straw g) (mix straw_night_deep straw_night g) dark))
				tint (mix tint (* twine (mix 1.0 0.35 dark)) tie))))
	(defq colour (+ own_light (lit tint bent to_eye sun sun_light sky reach (* (:y skin) (ball-dim place n ball)) shine gloss)))
	(vec4 (min (* lit_up colour) (vec3 1.0)) shown))
