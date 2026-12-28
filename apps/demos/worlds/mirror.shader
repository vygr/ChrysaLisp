;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, a hall of mirrors, a theme's pixel shader, ./theme.shader: a
; polished floor in red and cream, walls that are mirrors, in which that
; floor and the ball are seen, and along their tops gold with bulbs that chase.
; By night the bulbs are out, but for one now and then that is not sure, the
; mirrors bend what they show, and a lamp swings.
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

(defconst cream (vec3 0.68 0.6 0.46) red (vec3 0.25 0.018 0.035) cream_night (vec3 0.24 0.25 0.33) red_night (vec3 0.05 0.03 0.075)
	gold (vec3 0.95 0.66 0.24) bulb_light (vec3 1.0 0.78 0.4))

;where on a picture a place is, by whichever way its face looks
(defun over-it :vec2 (:vec3 at n)
	(if (> (abs (:y n)) 0.6) (:xz at) (if (> (abs (:x n)) (abs (:z n))) (:zy at) (:xy at))))

;the floor, one tile to a half cell, laid on the slant, at a place
(defun tiles-at :vec3 (:vec2 at :float dark)
	(defq p (* 1.4142 (vec2 (+ (:x at) (:y at)) (- (:x at) (:y at)))) i (floor p) q (abs (- (fract p) (vec2 0.5))) which (mod (+ (:x i) (:y i)) 2.0) gap (ease 0.47 0.485 (max (:x q) (:y q))) vein (noise2 (* 5.0 (+ p (* 0.7 (vec2 (noise2 (* 3.0 p)) 0.0))))))
	(* (mix (mix cream red which) (mix cream_night red_night which) dark) (- 1.0 (* 0.6 gap)) (+ 0.86 (* 0.28 vein))))

;bulbs, so many to a cell, u along their line and v across it, that chase, how
;bright a place is
(defun bulbs-at :float (:float u v many dark)
	(defq n (floor (* many u)) far (length (vec2 (/ (- (fract (* many u)) 0.5) many) v)) lit_now (mix (+ 0.25 (* 0.75 (ease 0.45 0.5 (abs (- (fract (- (* 0.25 n) (* 0.9 seconds))) 0.5)))))
			(* 0.8 (if (> (lattice2 (vec2 n 5.0)) 0.93) 1.0 0.0) (ease 0.35 0.45 (noise2 (vec2 (* 9.0 seconds) n)))) dark))
	(* lit_now (+ (- 1.0 (ease 0.016 0.026 far)) (* 0.35 (- 1.0 (ease 0.0 0.07 far))))))

(defun main :vec4 (:vec2 frag)
	;the light from all round, and from the lamps near, less of that in
	;what shines
	(defq near_light (* lamp_light (+ (lamps-at lamps_x lamps_z lamps_y place (normalize facing)) (lamps-at more_x more_z lamps_y place (normalize facing)))) sky (+ sky_light near_light) shone (+ sky_light (* 0.25 near_light)))
	(defq n (normalize facing) dark (dark-at (length (- (:xz place) (:xz ball))) phase dark_from dark_to) shown (* cover (mix 1.0 dark only_dark))
		to_eye (normalize (- eye place)) reach (sun-part sun_at n sun sun_on sun_texels sun_bias) at (over-it local n)
		tint (vec3 0.0) own_light (vec3 0.0) shine 0.5 gloss 80.0
		;the lamp that swings by night, how much of it falls here
		swing (+ (:xz ball) (* 1.6 (vec2 (sin (* 1.1 seconds)) (* 0.35 (cos (* 2.2 seconds)))))) pool (* dark (- 1.0 (ease 0.6 3.2 (length (- (:xz place) swing))))))
	(setq sky (+ sky (* pool (vec3 0.75 0.55 0.3))))
	(cond
		((is-kind (:x skin) +skin_floor)
			(setq tint (tiles-at at dark) shine 0.7 own_light (* (metal (vec3 0.95) n to_eye sun sun_light shone reach) (mix 0.1 0.07 dark))))
		((is-kind (:x skin) +skin_pit)
			;mirrors all round it, that show each other for ever
			(defq y (- (:y local)) ring (abs (- (fract (* 2.0 y)) 0.5)) u (* 1.2 (+ (:x local) (:z local))))
			(return (vec4 (min (* lit_up (+ (* (down-dim (:y local)) (tiles-at (vec2 u y) dark) sky) (* (down-dim (* 0.6 (:y local))) bulb_light (mix 1.0 0.25 dark) (+ (* 0.8 (- 1.0 (ease 0.02 0.07 ring))) (* 0.2 (- 1.0 (ease 0.0 0.3 ring))))))) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_steel)
			(return (vec4 (min (* lit_up (+ (seam-at local n skin) (metal steel_tint n to_eye sun sun_light shone reach))) (vec3 1.0)) shown)))
		((kind-from (:x skin) +skin_silver)
			(return (vec4 (min (* lit_up (metal (if (is-kind (:x skin) +skin_gold) gold_tint silver_tint) n to_eye sun sun_light shone reach)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_ground)
			;carpet, a figure in it
			(defq p (- (fract (* 1.5 at)) (vec2 0.5)) figure (abs (- (length p) (+ 0.27 (* 0.06 (cos (* 6.0 (atan2 (:y p) (:x p)))))))))
			(setq tint (mix (mix (vec3 0.26 0.02 0.04) (vec3 0.6 0.38 0.12) (- 1.0 (ease 0.02 0.035 figure))) (vec3 0.03 0.02 0.05) (* 0.8 dark)) shine 0.0))
		((> (:y n) 0.6)
			;a wall's top, gold, a red line with the bulbs down its middle
			(defq along_z (> (:z skin) 0.5) framed (is-kind (:x skin) +skin_frame) off (if framed (- (fract (* 2.0 (if along_z (:x at) (:y at)))) 0.5) (- (fract (+ (if along_z (:x local) (:z local)) 0.5)) 0.5))
				u (if along_z (:z local) (:x local)) v (if framed (* 0.5 off) off) line (- 1.0 (ease 0.028 0.034 (abs v))))
			(setq own_light (* bulb_light 1.5 (bulbs-at u v 6.0 dark)))
			(if (< line 0.5) (return (vec4 (min (* lit_up (+ own_light (metal (* gold (mix 1.0 0.5 dark)) n to_eye sun sun_light shone reach))) (vec3 1.0)) shown)))
			(setq tint (mix (vec3 0.3 0.015 0.02) (vec3 0.05 0.01 0.02) dark)))
		(:t ;a mirror: what is along the way it sends the eye, the ball, or the
			;floor, or the dark over it. It bends by night
			(defq bend (* dark 0.35 (vec3 (sin (+ (* 9.0 (:y at)) (* 3.0 (:x at)))) (* 0.6 (sin (+ (* 7.0 (:x at)) (* 0.7 seconds)))) (sin (+ (* 9.0 (:y at)) (* 3.0 (:x at))))))
				m (normalize (+ n bend)) d (- (* m (* 2.0 (dot m to_eye))) to_eye) down (max (- (:y d)) 0.02) far (min (/ (max (:y local) 0.0) down) 6.0) there (+ (:xz local) (* far (:xz d)))
				seen_it (if (< (:y d) -0.02) (* (tiles-at there dark) (+ sky (* sun_light 0.55)) (+ 0.35 (* 0.65 (- 1.0 (ease 0.5 6.0 far))))) (* 0.35 sky))
				;the ball in it
				to (- (:xyz ball) place) by (dot to d) miss (- (dot to to) (* by by)) round (/ miss (* (:w ball) (:w ball)))
				rim (- 1.0 (ease 0.014 0.024 (min (abs (- (:y at) 0.03)) (abs (- (:y at) 0.47))))) post (- 1.0 (ease 0.012 0.022 (abs (- (fract (+ (:x at) 0.5)) 0.5)))))
			(when (and (> by 0.0) (< round 1.0))
				(setq seen_it (* (+ 0.25 (* 0.9 (- 1.0 round))) (+ sky (* 0.5 sun_light)) (vec3 0.8 0.84 0.9))))
			(defq silver (+ (* (vec3 0.8 0.86 0.9) seen_it) (* 0.12 (metal (vec3 1.0) m to_eye sun sun_light shone reach))) trim (metal (* gold (mix 1.0 0.5 dark)) n to_eye sun sun_light shone reach))
			(return (vec4 (min (* lit_up (mix silver trim (max rim post))) (vec3 1.0)) shown))))
	(vec4 (min (* lit_up (+ own_light (lit tint n to_eye sun sun_light sky reach (* (:y skin) (ball-dim place n ball)) shine gloss))) (vec3 1.0)) shown))
