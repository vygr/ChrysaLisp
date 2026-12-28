;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, a fish tank, a theme's pixel shader, ./theme.shader: walls of
; coral on pale sand, in water, ./water.shader, that runs along the maze as
; the box is tilted and back again as it is not. In the dark world the coral
; glows by itself.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./theme.shader")

(deftexture sand :mip)
(deftexture gravel :mip)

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

;the water: how far it has gone east and south, cells, and how fast it goes
(definput :vec4 wash)

(defconst bed (vec3 0.88 0.8 0.58) bed_deep (vec3 0.52 0.47 0.34) bed_night (vec3 0.42 0.46 0.5) bed_night_deep (vec3 0.13 0.16 0.22)
	water (vec3 0.0 0.62 0.95) water_night (vec3 0.01 0.07 0.18) glass (vec3 0.5 0.8 0.76) glass_night (vec3 0.1 0.24 0.3))

;where on a picture a place is, by whichever way its face looks
(defun over-it :vec2 (:vec3 at n)
	(if (> (abs (:y n)) 0.6) (:xz at) (if (> (abs (:x n)) (abs (:z n))) (:zy at) (:xy at))))

;a face's normal, leant so much each way across it
(defun leant-by :vec3 (:vec3 n :vec2 lean)
	(normalize (+ n (if (> (abs (:y n)) 0.6) (vec3 (:x lean) 0.0 (:y lean)) (if (> (abs (:x n)) (abs (:z n))) (vec3 0.0 (:y lean) (:x lean)) (vec3 (:x lean) (:y lean) 0.0))))))

;the net of light the top of the water throws on what is under it, 0 to 1
(defun net-at :float (:vec2 at)
	(defq a (- 1.0 (abs (- (* 2.0 (noise2 (+ (* 2.3 at) (vec2 (* 0.35 seconds) (* 0.21 seconds))))) 1.0)))
		b (- 1.0 (abs (- (* 2.0 (noise2 (- (* 3.1 at) (vec2 (* 0.27 seconds) (* -0.33 seconds))))) 1.0))))
	(pow (* a b) 5.0))

;a coral's colour, in patches a cell or two wide: ivory, blush, rose, and
;ivory again gone to peach
(defun coral-at :vec3 (:float which)
	(defq c (mix (vec3 1.0 0.72 0.55) (vec3 0.98 0.92 0.78) (ease 0.3 0.4 which)))
	(setq c (mix c (vec3 1.0 0.62 0.66) (ease 0.47 0.55 which)))
	(mix c (vec3 0.93 0.33 0.45) (ease 0.62 0.7 which)))

;a lump of coral of a cell of a lattice: how far off its middle a place is,
;both ways and in all, and a number of its own
(defun lump-at :vec4 (:vec2 q i)
	(defq off (- q i (vec2 (+ 0.2 (* 0.6 (lattice2 i))) (+ 0.2 (* 0.6 (lattice2 (+ i (vec2 31.0 17.0))))))))
	(vec4 off (length off) (lattice2 (+ i (vec2 3.0 8.0)))))

(defun main :vec4 (:vec2 frag)
	;the light from all round, and from the lamps near, less of that in
	;what shines
	(defq near_light (* lamp_light (+ (lamps-at lamps_x lamps_z lamps_y place (normalize facing)) (lamps-at more_x more_z lamps_y place (normalize facing)))) sky (+ sky_light near_light) shone (+ sky_light (* 0.25 near_light)))
	(defq n (normalize facing) dark (dark-at (length (- (:xz place) (:xz ball))) phase dark_from dark_to) shown (* cover (mix 1.0 dark only_dark))
		to_eye (normalize (- eye place)) reach (sun-part sun_at n sun sun_on sun_texels sun_bias) at (over-it local n)
		tint (vec3 0.0) bent n shine 0.1 gloss 20.0 own_light (vec3 0.0)
		net (net-at (- (:xz local) (* 0.6 (:xy wash)) (vec2 0.0 (:y local)))))
	(cond
		((is-kind (:x skin) +skin_floor)
			(defq w (texture sand (/ at 2.5)))
			(setq bent (leant-by n (* 0.6 (- (:xy w) (vec2 0.5)))) shine 0.15 gloss 30.0
				tint (mix (mix bed_deep bed (:z w)) (mix bed_night_deep bed_night (:z w)) dark)))
		((is-kind (:x skin) +skin_pit)
			(defq w (texture sand (/ (vec2 (+ (:x local) (:z local)) (:y local)) 2.0)))
			(return (vec4 (min (* lit_up (lit (* (down-dim (:y local)) (mix (* 0.8 (mix water bed_deep (:z w))) (mix water_night bed_night_deep (:z w)) dark)) n to_eye sun sun_light sky reach 1.0 0.1 20.0)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_steel)
			(return (vec4 (min (* lit_up (+ (seam-at local n skin) (metal steel_tint n to_eye sun sun_light shone reach))) (vec3 1.0)) shown)))
		((kind-from (:x skin) +skin_silver)
			(return (vec4 (min (* lit_up (metal (if (is-kind (:x skin) +skin_gold) gold_tint silver_tint) n to_eye sun sun_light shone reach)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_ground)
			;the stones a tank has, blue and white and a few pink
			(defq w (texture gravel (/ at 1.1)) own (noise2 (* 5.0 at)))
			(setq bent (leant-by n (* 0.9 (- (:xy w) (vec2 0.5)))) shine 0.4
				tint (* (+ 0.25 (* 0.9 (:z w))) (mix 1.0 0.35 dark) (mix (mix (vec3 0.08 0.35 0.85) (vec3 0.8 0.92 1.0) (ease 0.5 0.6 own)) (vec3 1.0 0.35 0.6) (ease 0.68 0.72 own)))))
		((is-kind (:x skin) +skin_frame)
			;the edge of the tank, thick glass
			(setq shine 0.95 gloss 90.0 tint (* (+ 0.8 (* 0.25 (noise2 (* 1.3 at)))) (mix glass glass_night dark)) own_light (* 0.12 (mix glass glass_night dark))))
		(:t ;coral: lumps, each with small mouths all over it
			(defq which (noise2 (+ (* 0.85 (:xz local)) (vec2 7.0 3.0))) hue (coral-at which)
				;each lump by the nearest of the middles about it, none in a row
				q (* 5.5 (+ at (* 0.12 (vec2 (noise2 (* 4.0 at)) (noise2 (+ (vec2 9.0 4.0) (* 4.0 at))))))) i (floor q) a (lump-at q i) b (lump-at q (+ i (vec2 (if (> (:x (fract q)) 0.5) 1.0 -1.0) 0.0)))
				c (lump-at q (+ i (vec2 0.0 (if (> (:y (fract q)) 0.5) 1.0 -1.0)))) nearer (if (< (:z b) (:z a)) b a) near (if (< (:z c) (:z nearer)) c nearer) lump (- 1.0 (ease 0.15 0.75 (:z near)))
				p2 (* 19.0 at) i2 (floor p2) q2 (- p2 i2 (vec2 (+ 0.35 (* 0.3 (lattice2 i2))) (+ 0.35 (* 0.3 (lattice2 (+ i2 (vec2 5.0 11.0))))))) mouth (- 1.0 (ease 0.1 0.3 (length q2))))
			(setq bent (leant-by n (+ (* 1.7 (:xy near)) (* -1.2 mouth q2))) shine 0.2 gloss 18.0
				tint (* hue (+ 0.4 (* 0.6 lump)) (- 1.0 (* 0.5 mouth)) (+ 0.8 (* 0.4 (:w near))) (mix 1.0 0.42 dark))
				own_light (* dark hue (+ (* 0.75 mouth (ease 0.2 0.6 (:w near))) (* 0.05 lump))))))
	(defq colour (+ own_light (lit tint bent to_eye sun sun_light sky reach (* (:y skin) (ball-dim place n ball)) shine gloss)))
	;the net of light, only where the sun gets to, that of the floor the water's
	(when (kind-from (:x skin) +skin_wall)
		(setq colour (+ colour (* net (+ 0.25 (* 0.75 reach)) (max (:y n) 0.25) (mix 0.9 0.4 dark) sun_light (+ (* 0.6 tint) (vec3 0.03 0.08 0.09))))
			colour (mix colour (mix water water_night dark) 0.1)))
	(vec4 (min (* lit_up colour) (vec3 1.0)) shown))
