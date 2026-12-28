;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, inside a space station, a theme's pixel shader, ./theme.shader: by
; day white gloss panels with dark seams, vents and small lamps in some, and
; walls with an orange band along their tops. By night the panels of the floor are
; gone to glass, in a frame, and under it are the stars and a planet that
; turns, further off than the floor, so they go by slower as the eye goes.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./theme.shader")
(import "./space.shader")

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

;the planet it is over, ./look.inc's (look-planet-vals): its middle from the
;eye, in its radii; how high over it the light is, of how high it is over
;the level; its pole, the way out at its longitude 0, its maps' sizes, its
;air's colours, the clock of its weather, its storms, and its rings, as
;lib/gpu/shaders/planet.shader and planet_rings.shader have them
(definput :vec3 planet pole meridian)
(definput :float space_high cloud_clock)
(definput :vec2 planet_pixels cloud_pixels)
(definput :vec3 air_blue air_red)
(definput :vec4 storm0 storm1 storm2 ring)
(definput :vec3 ring_light ring_dark)

(defvarying :vec3 place facing local skin sun_at)

;what is under a floor of glass, way from the eye to a place of it
(defun space-under :vec3 (:vec3 way at)
	(space-seen (+ (/ (:xz way) (max (- (:y way)) 0.1)) (* 0.045 (:xz at))) planet (normalize (* sun (vec3 1.0 space_high 1.0))) pole meridian planet_pixels cloud_pixels air_blue air_red cloud_clock storm0 storm1 storm2 ring ring_light ring_dark))

;where on a picture a place is, by whichever way its face looks
(defun over-it :vec2 (:vec3 at n)
	(if (> (abs (:y n)) 0.6) (:xz at) (if (> (abs (:x n)) (abs (:z n))) (:zy at) (:xy at))))

;how far in from the edge of a round cornered panel a place is, p from its
;middle and half how big it is, below 0 outside it
(defun panel-in :float (:vec2 p half :float round)
	(defq q (+ (- (abs p) half) (vec2 round)))
	(- round (length (max q (vec2 0.0))) (min (max (:x q) (:y q)) 0.0)))

(defconst white (vec3 0.6 0.62 0.64) hull (vec3 0.1 0.115 0.14) seam_dark (vec3 0.05 0.055 0.065)
	orange (vec3 0.85 0.26 0.04) blue (vec3 0.16 0.55 1.0))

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
		tint (vec3 0.0) own_light (vec3 0.0) shine 0.6 polish 1.0 bent n)
	(cond
		((is-kind (:x skin) +skin_floor)
			(defq cell (floor at) p (- (fract at) (vec2 0.5)) own (lattice2 cell) kind (lattice2 (+ cell (vec2 31.0 7.0))) inner (panel-in p (vec2 0.485) 0.07)
				rim (- 1.0 (ease 0.0 0.035 inner)) panel (* white (+ 0.93 (* 0.1 own)) (ease -0.012 0.0 inner)))
			;one in five a vent, one in eight has a lamp at a corner
			(when (< kind 0.2)
				(defq v (panel-in p (vec2 0.3 0.24) 0.05) slat (ease 0.12 0.2 (abs (- (fract (* 9.0 (:y p))) 0.5))))
				(setq panel (mix panel (* white (mix 0.16 0.62 slat)) (ease 0.0 0.012 v))))
			(when (> kind 0.87)
				(defq far (length (- p (vec2 0.36 0.36))))
				(setq own_light (* (- 1.0 dark) (if (> own 0.5) orange blue) (+ (- 1.0 (ease 0.025 0.035 far)) (* 0.25 (- 1.0 (ease 0.02 0.12 far)))))))
			;glass by night, in a frame, what is under it past it
			(defq frame (- 1.0 (ease 0.01 0.018 inner)) out (* (space-under (- place eye) place) (ease 0.0 0.05 inner)))
			(setq tint (mix panel (* hull frame) dark) own_light (+ own_light (* dark (- 1.0 frame) out))
				bent (normalize (+ n (* 0.35 rim (vec3 (:x p) 0.0 (:y p))))) polish (mix 1.0 0.35 dark)))
		((is-kind (:x skin) +skin_pit)
			;a lock down through the hull, a lamp round it at each deck
			(defq y (- (:y local)) deck (abs (- (fract (* 1.4 y)) 0.5)) lamp (- 1.0 (ease 0.03 0.06 deck)))
			(return (vec4 (min (* lit_up (+ (* (down-dim (:y local)) (mix (* 0.55 white) hull dark) sky (+ 0.6 (* 0.4 (ease 0.05 0.1 (abs (- deck 0.3)))))) (* (down-dim (* 0.7 (:y local))) (mix orange (vec3 1.0 0.12 0.06) dark) (+ lamp (* 0.2 (- 1.0 (ease 0.0 0.3 deck))))))) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_steel)
			(return (vec4 (min (* lit_up (+ (seam-at local n skin) (metal steel_tint n to_eye sun sun_light shone reach))) (vec3 1.0)) shown)))
		((kind-from (:x skin) +skin_silver)
			(return (vec4 (min (* lit_up (metal (if (is-kind (:x skin) +skin_gold) gold_tint silver_tint) n to_eye sun sun_light shone reach)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_ground)
			;the deck it stands on, a grating, and past it by night space
			(defq g (abs (- (fract (* 5.0 at)) (vec2 0.5))) bar (ease 0.34 0.4 (max (:x g) (:y g))))
			(setq tint (mix (* (vec3 0.2 0.21 0.23) (+ 0.35 (* 0.65 bar))) (* hull 0.6 bar) dark) own_light (* dark (- 1.0 bar) 0.7 (space-under (- place eye) place)) polish 0.2))
		((> (:y n) 0.6)
			;the top of a wall or of the frame: a band down its middle, orange by
			;day, and by night lit, dark seams across it
			(defq across (> (:z skin) 0.5) framed (is-kind (:x skin) +skin_frame)
				off (if framed (- (fract (* 2.0 (if across (:x at) (:y at)))) 0.5) (- (fract (+ (if across (:x local) (:z local)) 0.5)) 0.5))
				u (if across (:z local) (:x local)) band (- 1.0 (ease 0.028 0.034 (abs off))) joint (- 1.0 (ease 0.006 0.014 (abs (- (fract (+ u 0.5)) 0.5))))
				lip (ease 0.044 0.052 (abs off)))
			(if framed (setq band (- 1.0 (ease 0.08 0.1 (abs off))) lip 0.0))
			(setq tint (* (mix (mix white orange band) (mix hull (vec3 0.02) band) dark) (- 1.0 (* 0.8 joint)) (- 1.0 (* 0.75 lip)))
				own_light (* dark band blue (+ 0.55 (* 0.9 (pow (fract (- (* 0.25 u) (* 0.35 seconds))) 10.0))))))
		(:t ;its side: a seam above and below, and a lit foot
			(defq y (:y at) u (:x at) lines (min (abs (- y 0.13)) (abs (- y 0.4))) upright (abs (- (fract (+ (* 2.0 u) 0.5)) 0.5)) cut (* (ease 0.004 0.014 lines) (ease 0.008 0.02 upright)))
			(setq tint (* (mix white hull dark) (+ 0.15 (* 0.85 cut))) own_light (* (mix (vec3 0.5 0.5 0.46) (* 0.8 blue) dark) (- 1.0 (ease 0.0 0.05 (abs (- y 0.02))))))))
	(defq edge (pow (- 1.0 (max (dot bent to_eye) 0.0)) 4.0) shows (* polish (gloss-at place to_eye bent) (+ (mix 0.17 0.08 dark) (* 0.5 edge)) (mix (vec3 1.0) (vec3 0.6 0.8 1.0) dark)))
	(vec4 (min (* lit_up (+ own_light (* shows (+ 0.35 (* 0.65 reach))) (lit tint bent to_eye sun sun_light sky reach (* (:y skin) (ball-dim place n ball)) shine 110.0))) (vec3 1.0)) shown))
