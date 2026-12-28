;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, a day at the beach, a theme's pixel shader, ./theme.shader: walls
; of wet sand patted up as a castle's are, a flint and a shell stuck in
; them here and there, on dry sand the wind has rippled, with starfish on
; it. What pits there are have the sea at their foot. In the dark world the
; moon is on it, and some of the sand glows blue, as it does where the
; surf has been.
;
; Its picture is ./bake_sand.lisp's, four cells across, how it leans in red
; and green, how pale it is in blue, and how high its ripples in alpha.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./theme.shader")

(deftexture sand :mip)

;what every shader of a level is given, ./look.inc's: the way to the light,
;its colour, the light from all round, the eye; the ball, its place and how
;big it is; the fade, how much there is of what is drawn, is that only as
;far as the dark world is come, 1, over another theme's light one, and how
;lit the level is, ./theme.shader; and the light's map
(definput :vec3 sun sun_light sky_light eye)
(definput :vec4 ball)
(definput :float phase dark_from dark_to cover only_dark lit_up)
(definput :float sun_on sun_texels sun_bias)
;the lamps there are, how far east and south each is, four and four, how
;high they all are, and their light, ./theme.shader's (lamps-at)
(definput :vec4 lamps_x lamps_z more_x more_z)
(definput :float lamps_y)
(definput :vec3 lamp_light)

(defvarying :vec3 place facing local skin sun_at)

(defconst beach_cells 4.0
	dry (vec3 1.0 0.9 0.68) dry_deep (vec3 0.62 0.49 0.31) wet (vec3 0.78 0.6 0.37) wet_deep (vec3 0.42 0.29 0.16)
	dry_night (vec3 0.38 0.43 0.58) dry_night_deep (vec3 0.09 0.11 0.19) wet_night (vec3 0.24 0.28 0.42) wet_night_deep (vec3 0.03 0.04 0.09)
	star (vec3 0.95 0.33 0.14) star_night (vec3 0.35 0.2 0.45) shell (vec3 0.95 0.88 0.8)
	sea (vec3 0.05 0.42 0.45) sea_night (vec3 0.02 0.1 0.2) surf (vec3 0.05 0.35 0.75))

;where on a picture a place is, by whichever way its face looks
(defun over-it :vec2 (:vec3 at n)
	(if (> (abs (:y n)) 0.6) (:xz at) (if (> (abs (:x n)) (abs (:z n))) (:zy at) (:xy at))))

;a face's normal, leant as a picture has it
(defun leant :vec3 (:vec3 n :vec4 w :float much)
	(defq x (* much (- (:x w) 0.5)) y (* much (- (:y w) 0.5)))
	(normalize (+ n (if (> (abs (:y n)) 0.6) (vec3 x 0.0 y) (if (> (abs (:x n)) (abs (:z n))) (vec3 0.0 y x) (vec3 x y 0.0))))))

;how much of a starfish is at a place, in the one cell of some that has one:
;five arms, each thin at its end, turned as it lies
(defun starfish :float (:vec2 at)
	(defq i (floor at) p (- at i (vec2 (+ 0.3 (* 0.4 (lattice2 i))) (+ 0.3 (* 0.4 (lattice2 (+ i (vec2 17.0 5.0))))))) far (length p)
		arm (abs (- (fract (+ (* 0.7958 (+ (atan2 (:y p) (:x p)) 3.1416)) (lattice2 (+ i (vec2 3.0 41.0))))) 0.5)))
	(if (> (lattice2 (+ i (vec2 29.0 11.0))) 0.87) (- 1.0 (ease 0.85 1.0 (/ far (mix 0.06 0.17 (ease 0.12 0.5 arm))))) 0.0))

(defun main :vec4 (:vec2 frag)
	;the light from all round, and from the lamps near, less of that in
	;what shines
	(defq near_light (* lamp_light (+ (lamps-at lamps_x lamps_z lamps_y place (normalize facing)) (lamps-at more_x more_z lamps_y place (normalize facing)))) sky (+ sky_light near_light) shone (+ sky_light (* 0.25 near_light)))
	(defq n (normalize facing) dark (dark-at (length (- (:xz place) (:xz ball))) phase dark_from dark_to) shown (* cover (mix 1.0 dark only_dark))
		to_eye (normalize (- eye place)) reach (sun-part sun_at n sun sun_on sun_texels sun_bias) at (over-it local n)
		tint (vec3 0.0) bent n shine 0.03 gloss 10.0 glint 0.0)
	(cond
		((is-kind (:x skin) +skin_floor)
			(defq w (texture sand (/ at beach_cells)) fish (starfish at) damp (ease 0.55 0.8 (noise2 (* at 0.8))))
			(setq bent (leant n w (mix 0.95 0.4 fish)) glint (* dark (ease 0.55 0.85 (noise2 (+ (vec2 3.0 8.0) (* at 0.6)))) (ease 0.4 1.0 (:w w)) 0.55)
				tint (mix (mix (mix dry_deep dry (:z w)) (mix wet_deep wet (:z w)) (* 0.3 damp)) (mix dry_night_deep dry_night (:z w)) dark)
				tint (mix tint (* (mix star star_night dark) (+ 0.55 (* 0.8 (:z w)))) fish)))
		((is-kind (:x skin) +skin_pit)
			(defq w (texture sand (/ (vec2 (+ (:x local) (:z local)) (* 2.0 (:y local))) beach_cells)))
			;the sea has come in at the foot of it
			(when (> (:y n) 0.6)
				(defq wave (noise2 (* (:xz local) 9.0)))
				(return (vec4 (min (* lit_up (mix sea sea_night dark) (+ 0.35 (* 0.5 wave) (* 0.8 (ease 0.72 0.9 wave)))) (vec3 1.0)) shown)))
			(return (vec4 (min (* lit_up (lit (* (mix (mix wet_deep wet (:z w)) (mix wet_night_deep wet_night (:z w)) dark) (mix 0.4 1.0 (down-dim (:y local)))) n to_eye
				sun sun_light (* sky 1.15 (down-dim (:y local))) reach 1.0 0.1 20.0)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_steel)
			(return (vec4 (min (* lit_up (+ (seam-at local n skin) (metal steel_tint n to_eye sun sun_light shone reach))) (vec3 1.0)) shown)))
		((kind-from (:x skin) +skin_silver)
			(return (vec4 (min (* lit_up (metal (if (is-kind (:x skin) +skin_gold) gold_tint silver_tint) n to_eye sun sun_light shone reach)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_ground)
			(defq w (texture sand (/ at 9.0)))
			(setq bent (leant n w 1.2) tint (mix (mix dry_deep dry (:z w)) (mix dry_night_deep dry_night (:z w)) dark)))
		(:t ;a castle's wall, wetter towards its foot, with bits stuck in it
			(defq fine (noise2 (* at 70.0)) coarse (noise2 (* at 24.0)) pat (noise2 (* at 5.0)) g (+ (* 0.45 fine) (* 0.3 coarse) (* 0.25 pat))
				i (floor (* at 7.0)) bit (length (- (fract (* at 7.0)) (vec2 0.5))) own (lattice2 (+ i (vec2 7.0 3.0)))
				stuck (if (> own 0.93) (- 1.0 (ease 0.22 0.34 bit)) 0.0) up_it (if (> (:y n) 0.6) 1.0 (ease 0.0 0.5 (:y local))))
			(setq bent (normalize (+ n (* 0.35 (vec3 (- fine 0.5) (- coarse 0.5) (- pat 0.5))))) shine (mix 0.03 0.25 stuck)
				tint (mix (mix (mix wet_deep wet g) (mix wet dry g) (* 0.6 up_it)) (mix (mix wet_night_deep wet_night g) (mix wet_night dry_night g) (* 0.55 up_it)) dark)
				tint (mix tint (* (if (> own 0.965) shell (vec3 0.3 0.31 0.34)) (mix 1.0 0.4 dark)) stuck))))
	(defq colour (+ (lit tint bent to_eye sun sun_light sky reach (* (:y skin) (ball-dim place n ball)) shine gloss) (* surf glint)))
	(vec4 (min (* lit_up colour) (vec3 1.0)) shown))
