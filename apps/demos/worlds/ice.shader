;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the far north, a theme's pixel shader, ./theme.shader: walls of
; ice cut in blocks, cracks seen down in them, on snow the wind has packed,
; swept off the ice under it here and there. A pit is a crevasse, bluer the
; deeper. In the dark world the northern lights go over it.
;
; Its pictures are others' made cold: the snow is the beach's sand,
; data/sand.cpm, and the cracks are the joints of the ring of stones' flags,
; data/flags.cpm.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./theme.shader")

(deftexture sand :mip)
(deftexture flag :mip)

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

(defconst drift_cells 6.0 crack_cells 3.0
	snow (vec3 0.95 0.97 1.0) snow_deep (vec3 0.62 0.72 0.86) snow_night (vec3 0.27 0.34 0.46) snow_night_deep (vec3 0.09 0.13 0.22)
	ice (vec3 0.25 0.62 0.8) ice_deep (vec3 0.03 0.22 0.38) ice_night (vec3 0.13 0.32 0.48) ice_night_deep (vec3 0.01 0.06 0.14)
	crack (vec3 0.85 0.96 1.0) green (vec3 0.1 0.95 0.5) violet (vec3 0.5 0.2 0.9))

;where on a picture a place is, by whichever way its face looks
(defun over-it :vec2 (:vec3 at n)
	(if (> (abs (:y n)) 0.6) (:xz at) (if (> (abs (:x n)) (abs (:z n))) (:zy at) (:xy at))))

;a face's normal, leant as a picture has it
(defun leant :vec3 (:vec3 n :vec4 w :float much)
	(defq x (* much (- (:x w) 0.5)) y (* much (- (:y w) 0.5)))
	(normalize (+ n (if (> (abs (:y n)) 0.6) (vec3 x 0.0 y) (if (> (abs (:x n)) (abs (:z n))) (vec3 0.0 y x) (vec3 x y 0.0))))))

;the northern lights on what they are over, that sway as they go
(defun aurora :vec3 (:vec2 at)
	(defq sway (+ (* 0.16 (:x at)) (* 0.9 (noise2 (vec2 (* 0.22 (:y at)) (* 0.11 seconds)))) (* 0.03 seconds)) band (ease 0.45 0.9 (noise2 (vec2 (* 3.0 sway) (* 0.06 seconds)))))
	(* band (mix green violet (ease 0.35 0.8 (noise2 (+ (vec2 9.0 2.0) (* 0.25 at)))))))

;clear ice: at a place of it, seen along down, cracks on it and others
;deeper, that move against them as the eye does
(defun clear-ice :vec3 (:vec2 at down :float dark)
	(defq near (texture flag (/ at crack_cells)) far (texture flag (+ (vec2 0.37 0.61) (/ (+ at (* 0.22 down)) (* 1.7 crack_cells))))
		line (- 1.0 (ease 0.13 0.24 (:z near))) deep_line (- 1.0 (ease 0.12 0.3 (:z far))) cloud (noise2 (* at 2.3)))
	(+ (mix (mix ice_deep ice (+ 0.25 (* 0.6 cloud))) (mix ice_night_deep ice_night (+ 0.2 (* 0.7 cloud))) dark)
		(* crack (mix 1.0 0.35 dark) (+ (* 0.55 line) (* 0.22 deep_line)))))

(defun main :vec4 (:vec2 frag)
	;the light from all round, and from the lamps near, less of that in
	;what shines
	(defq near_light (* lamp_light (+ (lamps-at lamps_x lamps_z lamps_y place (normalize facing)) (lamps-at more_x more_z lamps_y place (normalize facing)))) sky (+ sky_light near_light) shone (+ sky_light (* 0.25 near_light)))
	(defq n (normalize facing) dark (dark-at (length (- (:xz place) (:xz ball))) phase dark_from dark_to) shown (* cover (mix 1.0 dark only_dark))
		to_eye (normalize (- eye place)) reach (sun-part sun_at n sun sun_on sun_texels sun_bias) at (over-it local n)
		tint (vec3 0.0) bent n shine 0.12 gloss 30.0 own_light 0.0
		down (if (> (abs (:y n)) 0.6) (:xz to_eye) (if (> (abs (:x n)) (abs (:z n))) (:zy to_eye) (:xy to_eye))))
	(cond
		((is-kind (:x skin) +skin_floor)
			(defq w (texture sand (/ at drift_cells)) bare (ease 0.6 0.72 (+ (noise2 (* at 0.75)) (* 0.12 (- 0.5 (:w w))))) glint (if (> (lattice2 (floor (* at 110.0))) 0.99) 1.0 0.0))
			(setq bent (leant n w (mix 0.6 0.05 bare)) shine (mix (+ 0.08 (* 0.9 glint)) 0.9 bare) gloss (mix 20.0 90.0 bare)
				tint (mix (mix (mix snow_deep snow (:z w)) (mix snow_night_deep snow_night (:z w)) dark) (clear-ice at down dark) bare)))
		((is-kind (:x skin) +skin_pit)
			;blue, and bluer, and some of the light comes through it
			(defq q (vec2 (+ (:x local) (:z local)) (:y local)) deep (clamp (* -0.42 (:y local)) 0.0 1.0) band (noise2 (* q (vec2 1.1 7.0))))
			(return (vec4 (min (* lit_up (+ 0.6 (* 0.5 band)) (mix (mix (vec3 0.42 0.74 0.88) (vec3 0.0 0.1 0.26) deep) (mix (vec3 0.08 0.24 0.4) (vec3 0.0 0.015 0.05) deep) dark)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_steel)
			(return (vec4 (min (* lit_up (+ (seam-at local n skin) (metal steel_tint n to_eye sun sun_light shone reach))) (vec3 1.0)) shown)))
		((kind-from (:x skin) +skin_silver)
			(return (vec4 (min (* lit_up (metal (if (is-kind (:x skin) +skin_gold) gold_tint silver_tint) n to_eye sun sun_light shone reach)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_ground)
			(defq w (texture sand (/ at 11.0)))
			(setq bent (leant n w 0.8) tint (mix (mix snow_deep snow (:z w)) (mix snow_night_deep snow_night (:z w)) dark)))
		(:t ;blocks two to a cell, rimed where they meet, snow lying on top
			(defq run (if (> (abs (:y n)) 0.6) (if (> (:z skin) 0.5) (:z local) (:x local)) (:x at)) gap (abs (- (fract (* 2.0 run)) 0.5)) rime (ease 0.42 0.49 gap)
				lying (* (ease 0.75 0.95 (:y n)) (ease 0.58 0.74 (noise2 (* at 4.1)))))
			(setq tint (mix (clear-ice at down dark) (mix snow snow_night dark) (max (* 0.45 rime) (* 0.7 lying))) shine (mix 0.6 0.1 lying) gloss 80.0
				own_light (* (- 1.0 lying) 0.12) bent (normalize (+ n (* 0.12 (vec3 (- (noise2 (* at 6.0)) 0.5) 0.0 (- (noise2 (* at 7.3)) 0.5))))))))
	(defq colour (+ (lit tint bent to_eye sun sun_light sky reach (* (:y skin) (ball-dim place n ball)) shine gloss) (* own_light tint) (* 0.2 dark tint 3.0 (aurora (:xz local)))))
	(vec4 (min (* lit_up colour) (vec3 1.0)) shown))
