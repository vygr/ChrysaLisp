;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, a grid, a theme's pixel shader, ./theme.shader: all of it gloss,
; white by day and black by night, in panels with light along their joints
; that goes by in pulses, and walls of glass edged in neon, blue here and
; orange there, ./neon.shader, that light the floor, ./spill.shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./theme.shader")
(import "./neon.shader")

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

(defconst white (vec3 0.5 0.545 0.6) black (vec3 0.012 0.017 0.028))

;where on a picture a place is, by whichever way its face looks
(defun over-it :vec2 (:vec3 at n)
	(if (> (abs (:y n)) 0.6) (:xz at) (if (> (abs (:x n)) (abs (:z n))) (:zy at) (:xy at))))

;how far a place is from the joints of the panels, so many to a cell, in
;parts of a panel
(defun joint-at :float (:vec2 at :float many)
	(defq p (abs (- (fract (* many at)) (vec2 0.5))))
	(- 0.5 (max (:x p) (:y p))))

;how bright a pulse is that goes along a line, u along it, line which it is
(defun pulse-at :float (:float u line)
	(defq own (lattice2 (vec2 line 17.0)) way (if (> own 0.5) 1.0 -1.0))
	(pow (fract (+ (* 0.17 u way) (* 5.0 own) (* 0.3 seconds))) 14.0))

;what gloss shows of long lamps overhead, that slide over it as the eye goes
(defun gloss-at :float (:vec3 where from n)
	(defq d (- (* n (* 2.0 (dot n from))) from) s (+ (:xz where) (/ (* 3.0 (:xz d)) (max (abs (:y d)) 0.25))) p (abs (- (fract (* 0.21 (+ (:x s) (* 0.6 (:y s))))) 0.5)))
	(+ (* 0.75 (ease 0.36 0.45 p)) (* 0.25 (ease 0.1 0.45 p))))

(defun main :vec4 (:vec2 frag)
	;the light from all round, and from the lamps near, less of that in
	;what shines
	(defq near_light (* lamp_light (+ (lamps-at lamps_x lamps_z lamps_y place (normalize facing)) (lamps-at more_x more_z lamps_y place (normalize facing)))) sky (+ sky_light near_light) shone (+ sky_light (* 0.25 near_light)))
	(defq n (normalize facing) dark (dark-at (length (- (:xz place) (:xz ball))) phase dark_from dark_to) shown (* cover (mix 1.0 dark only_dark))
		to_eye (normalize (- eye place)) reach (sun-part sun_at n sun sun_on sun_texels sun_bias) at (over-it local n)
		tint (vec3 0.0) neon (neon-at (:xz local) dark) own_light (vec3 0.0) body (mix white black dark))
	(cond
		((is-kind (:x skin) +skin_floor)
			;panels two to a cell; the light goes along the joints of the cells
			(defq d (joint-at at 2.0) c (abs (- (fract (+ at (vec2 0.5))) (vec2 0.5))) line (min (:x c) (:y c)) along (if (< (:x c) (:y c)) (:y at) (:x at))
				which (if (< (:x c) (:y c)) (floor (+ (:x at) 0.5)) (+ 50.0 (floor (+ (:y at) 0.5)))) lit_panel (ease 0.9 0.95 (lattice2 (floor (* 2.0 at))))
				bright (+ (- 1.0 (ease 0.006 0.018 line)) (* 0.3 (- 1.0 (ease 0.0 0.09 line)))))
			(setq tint (* body (- 1.0 (* 0.75 (- 1.0 (ease 0.012 0.03 d)))) (+ 0.94 (* 0.12 (lattice2 (floor (* 2.0 at))))))
				own_light (+ (* (mix (vec3 0.03 0.6 1.0) (vec3 0.08 0.7 1.0) dark) bright (+ (mix 0.2 0.45 dark) (* 2.2 (pulse-at along which))))
					(* lit_panel (ease 0.05 0.12 d) (mix (vec3 0.16) (vec3 0.02 0.1 0.14) dark)))))
		((is-kind (:x skin) +skin_pit)
			;rings of light that go down it
			(defq y (- (:y local)) ring (abs (- (fract (- (* 1.5 y) (* 0.45 seconds))) 0.5)))
			(return (vec4 (min (* lit_up (+ (* (down-dim (:y local)) (mix (vec3 0.2 0.22 0.25) black dark)) (* (down-dim (* 0.8 (:y local))) (vec3 0.08 0.7 1.0) (+ (* 0.9 (- 1.0 (ease 0.02 0.06 ring))) (* 0.18 (- 1.0 (ease 0.0 0.35 ring))))))) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_steel)
			(return (vec4 (min (* lit_up (+ (seam-at local n skin) (metal steel_tint n to_eye sun sun_light shone reach))) (vec3 1.0)) shown)))
		((kind-from (:x skin) +skin_silver)
			(return (vec4 (min (* lit_up (metal (if (is-kind (:x skin) +skin_gold) gold_tint silver_tint) n to_eye sun sun_light shone reach)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_ground)
			(defq d (joint-at at 0.5))
			(setq tint body own_light (* (vec3 0.06 0.6 1.0) (mix 0.35 0.7 dark) (+ (- 1.0 (ease 0.006 0.014 d)) (* 0.25 (- 1.0 (ease 0.0 0.08 d)))))))
		((is-kind (:x skin) +skin_frame)
			;one line of light round it
			(defq off (if (> (:z skin) 0.5) (:x at) (:y at)) rim (abs (- (fract (* 2.0 off)) 0.5)))
			(setq tint body own_light (* (vec3 0.08 0.7 1.0) (mix 0.5 0.9 dark) (- 1.0 (ease 0.03 0.07 rim)))))
		((> (:y n) 0.6)
			;a wall's top: a line down each edge of it, the glass between
			(defq off (abs (- (fract (+ (if (> (:z skin) 0.5) (:x local) (:z local)) 0.5)) 0.5)) u (if (> (:z skin) 0.5) (:z local) (:x local)) rail (* (ease 0.022 0.034 off) (- 1.0 (ease 0.1 0.12 off))))
			(setq tint (* body (- 1.0 (* 0.92 rail))) own_light (* neon (+ (* rail (+ 1.0 (* 1.6 (pulse-at u (+ 90.0 (floor (* 2.0 (+ (:x local) (:z local))))))))) (mix 0.1 0.16 dark)))))
		(:t ;its side: lit along its head and its foot, and down through it
			(defq y (:y at) head (- 1.0 (ease 0.012 0.035 (abs (- y 0.465)))) foot (- 1.0 (ease 0.008 0.03 (abs (- y 0.035)))) rib (- 1.0 (ease 0.01 0.025 (abs (- (fract (+ (:x at) 0.5)) 0.5)))))
			(setq tint (* body (mix 0.6 0.85 dark)) own_light (* neon (+ head (* 0.8 foot) (* 0.3 rib) (* (mix 0.12 0.2 dark) (+ 0.4 y)))))))
	(defq edge (pow (- 1.0 (max (dot n to_eye) 0.0)) 4.0) shows (* (gloss-at place to_eye n) (+ (mix 0.2 0.13 dark) (* 0.5 edge)) (mix (vec3 1.0) (vec3 0.5 0.85 1.0) dark)))
	(vec4 (min (* lit_up (+ own_light (* shows (+ 0.35 (* 0.65 reach))) (lit tint n to_eye sun sun_light sky reach (* (:y skin) (ball-dim place n ball)) 0.55 120.0))) (vec3 1.0)) shown))
