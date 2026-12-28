;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, a toy box, a theme's pixel shader, ./theme.shader: a floor of soft
; mats that lock into each other, a shape pressed in some, and walls of
; building bricks with studs along their tops. By night the light is out,
; and stars stuck on the mats have a glow of their own.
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

;where on a picture a place is, by whichever way its face looks
(defun over-it :vec2 (:vec3 at n)
	(if (> (abs (:y n)) 0.6) (:xz at) (if (> (abs (:x n)) (abs (:z n))) (:zy at) (:xy at))))

;a brick's colour, one of five, by a number of its own
(defun brick-hue :vec3 (:float own)
	(if (< own 0.2) (vec3 0.72 0.05 0.04) (if (< own 0.4) (vec3 0.85 0.55 0.03) (if (< own 0.6) (vec3 0.03 0.22 0.65) (if (< own 0.8) (vec3 0.05 0.45 0.12) (vec3 0.8 0.8 0.76))))))

;a mat's, paler and softer
(defun mat-hue :vec3 (:float own)
	(if (< own 0.25) (vec3 0.24 0.42 0.5) (if (< own 0.5) (vec3 0.52 0.4 0.24) (if (< own 0.75) (vec3 0.3 0.45 0.28) (vec3 0.48 0.28 0.34)))))

;how far a place is outside a figure of so many points, below 0 in it: out to
;big at each, and to notch between them, each point folded onto the one line
(defun points-far :float (:vec2 p :float many big notch)
	(defq part (/ "6.28319" many) a (* part (abs (- (fract (+ (/ (atan2 (:x p) (:y p)) part) 0.5)) 0.5))) q (* (length p) (vec2 (sin a) (cos a)))
		tip (vec2 0.0 big) side (- (* notch (vec2 (sin (* 0.5 part)) (cos (* 0.5 part)))) tip) from (- q tip))
	(/ (- (* (:x from) (- (:y side))) (* (:y from) (- (:x side)))) (length side)))

;how far a place is outside the outline of a shape, one of four, below 0 in it
(defun shape-far :float (:vec2 p :float own)
	(cond
		((< own 0.25) (- (length p) 0.23))
		((< own 0.5) (- (max (abs (:x p)) (abs (:y p))) 0.2))
		((< own 0.75) (points-far p 3.0 0.29 0.145))
		(:t (points-far p 5.0 0.29 0.125))))

(defun main :vec4 (:vec2 frag)
	;the light from all round, and from the lamps near, less of that in
	;what shines
	(defq near_light (* lamp_light (+ (lamps-at lamps_x lamps_z lamps_y place (normalize facing)) (lamps-at more_x more_z lamps_y place (normalize facing)))) sky (+ sky_light near_light) shone (+ sky_light (* 0.25 near_light)))
	(defq n (normalize facing) dark (dark-at (length (- (:xz place) (:xz ball))) phase dark_from dark_to) shown (* cover (mix 1.0 dark only_dark))
		to_eye (normalize (- eye place)) reach (sun-part sun_at n sun sun_on sun_texels sun_bias) at (over-it local n)
		tint (vec3 0.0) own_light (vec3 0.0) shine 0.1 gloss 20.0 bent n night (vec3 0.2 0.24 0.42))
	(cond
		((is-kind (:x skin) +skin_floor)
			;the edge of a mat goes in and out, so they lock
			(defq wave (* 0.045 (sin (* 18.85 at))) moved (+ at (:yx wave)) cell (floor moved) p (- (fract moved) (vec2 0.5)) own (lattice2 cell) rim (- 0.5 (max (abs (:x p)) (abs (:y p)))) kind (lattice2 (+ cell (vec2 13.0 29.0)))
				seam_dim (ease 0.0 0.022 rim) far (if (< kind 0.45) (shape-far (- (fract at) (vec2 0.5)) (lattice2 (+ cell (vec2 3.0 51.0)))) 9.0) groove (- 1.0 (ease 0.006 0.018 (abs far))) dots (noise2 (* 46.0 at)))
			(setq tint (* (mix (vec3 1.0) night dark) (mat-hue own) (+ 0.35 (* 0.65 seam_dim)) (- 1.0 (* 0.45 groove)) (if (< far 0.0) 1.12 1.0) (+ 0.9 (* 0.16 dots))))
			;the stars, a few to a cell
			(defq s (* 2.5 at) si (floor s) sp (* 0.4 (- (fract s) (vec2 0.5) (* 0.5 (- (vec2 (lattice2 (+ si (vec2 2.0 5.0))) (lattice2 (+ si (vec2 7.0 1.0)))) (vec2 0.5))))) star (points-far sp 5.0 0.05 0.021))
			(when (> (lattice2 si) 0.72)
				(setq own_light (* dark (vec3 0.35 1.0 0.5) (+ (* 0.75 (- 1.0 (ease -0.002 0.004 star))) (* 0.16 (- 1.0 (ease 0.0 0.07 star))))) tint (mix tint (vec3 0.55 0.62 0.45) (* 0.5 (- 1.0 dark) (- 1.0 (ease -0.002 0.003 star)))))))
		((is-kind (:x skin) +skin_pit)
			;rings of a stacking toy, down and down
			(defq y (- (:y local)) k (* 2.5 y) roll (sin (* 3.1416 (fract k))))
			(return (vec4 (min (* lit_up (lit (* (mix (vec3 1.0) night dark) (brick-hue (fract (* 0.37 (floor k)))) (+ 0.35 (* 0.65 roll))) n to_eye sun sun_light (* sky 1.1 (down-dim (:y local))) reach 1.0 0.2 30.0)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_steel)
			(return (vec4 (min (* lit_up (+ (seam-at local n skin) (metal steel_tint n to_eye sun sun_light shone reach))) (vec3 1.0)) shown)))
		((kind-from (:x skin) +skin_silver)
			(return (vec4 (min (* lit_up (metal (if (is-kind (:x skin) +skin_gold) gold_tint silver_tint) n to_eye sun sun_light shone reach)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_ground)
			;the box's own boards, pine
			(defq board (floor (* 0.9 (:x at))) grain (noise2 (vec2 (* 11.0 (:x at)) (+ (* 0.7 (:y at)) (* 9.0 board)))))
			(setq tint (* (mix (vec3 1.0) night dark) (vec3 0.5 0.33 0.17) (+ 0.72 (* 0.4 grain)) (ease 0.0 0.03 (abs (- (fract (* 0.9 (:x at))) 0.5))))))
		((> (:y n) 0.6)
			;the studs, six to a cell, and each brick two of three
			(defq along_z (> (:z skin) 0.5) framed (is-kind (:x skin) +skin_frame) off (if framed (- (fract (* 2.0 (if along_z (:x at) (:y at)))) 0.5) (- (fract (+ (if along_z (:x local) (:z local)) 0.5)) 0.5))
				u (if along_z (:z local) (:x local)) v (if framed (* 0.5 off) off) k (* 6.0 u) s (vec2 (/ (- (fract k) 0.5) 6.0) (if framed (/ (- (fract (* 6.0 v)) 0.5) 6.0) v)) far (length s) brick (floor (* 2.0 u)) own (lattice2 (vec2 brick (floor (+ 0.5 (if along_z (:x local) (+ 40.0 (:z local))))))) cut (ease 0.004 0.012 (abs (- (fract (+ (* 2.0 u) 0.5)) 0.5))))
			(setq tint (* (mix (vec3 1.0) (* 1.3 night) dark) (brick-hue own) (+ 0.3 (* 0.7 cut)) (if (< far 0.042) 1.15 (+ 0.62 (* 0.38 (ease 0.042 0.06 far))))) shine 0.55 gloss 50.0
				bent (normalize (+ n (* (ease 0.026 0.036 far) (- 1.0 (ease 0.042 0.046 far)) 14.0 (vec3 (if along_z (:y s) (:x s)) 0.0 (if along_z (:x s) (:y s))))))))
		(:t ;its side: three bricks up, each row laid across the joints of the last
			(defq row (floor (/ (:y at) 0.167)) u (+ (* 2.0 (:x at)) (* 0.5 (mod row 2.0))) own (lattice2 (vec2 (floor u) (+ row (* 7.0 (floor (+ 0.5 (if (> (abs (:x n)) 0.5) (:x local) (+ 40.0 (:z local)))))))))
				cut (min (ease 0.004 0.014 (* 0.167 (- 0.5 (abs (- (fract (/ (:y at) 0.167)) 0.5))))) (ease 0.006 0.018 (- 0.5 (abs (- (fract u) 0.5))))))
			(setq tint (* (mix (vec3 1.0) (* 1.3 night) dark) (brick-hue own) (+ 0.3 (* 0.7 cut))) shine 0.55 gloss 50.0)))
	(vec4 (min (* lit_up (+ own_light (lit tint bent to_eye sun sun_light sky reach (* (:y skin) (ball-dim place n ball)) shine gloss))) (vec3 1.0)) shown))
