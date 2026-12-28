;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the drawer of a tool chest, a theme's pixel shader,
; ./theme.shader: a tray of brushed steel on a bench, its dividers of blue
; enamel worn to the metal along their edges, and rust come in from the
; walls. In the dark world its floor is blued near black, what has got at
; it is green, and its dividers are of pale enamel.
;
; Its picture is data/steel.cpm, ./bake_steel.lisp's, four cells across:
; how it was brushed, in its red; where rust takes first, in its green; and
; how one patch of that differs from another, in its blue.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./theme.shader")

(deftexture steel :mip)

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

(defconst steel_cells 4.0
	sheet (vec3 0.5 0.52 0.55) sheet_deep (vec3 0.27 0.29 0.32)
	blued (vec3 0.12 0.14 0.2) blued_deep (vec3 0.035 0.045 0.075)
	rust (vec3 0.5 0.2 0.06) rust_deep (vec3 0.17 0.06 0.025)
	green (vec3 0.13 0.36 0.31) green_deep (vec3 0.03 0.11 0.11)
	enamel (vec3 0.035 0.19 0.36) enamel_pale (vec3 0.6 0.76 0.7)
	bench (vec3 0.17 0.17 0.18) bench_deep (vec3 0.07 0.07 0.08))

;a place's texture on a wall or the frame, brushed along it
(defun along-it :vec4 (:vec3 n)
	(defq along (if (> (:z skin) 0.5) (:z local) (:x local)) over (if (> (:z skin) 0.5) (:x local) (:z local)))
	(if (< (abs (:y n)) 0.5) (setq over (+ over (:y local))))
	(texture steel (vec2 (/ along steel_cells) (+ 0.37 (/ (* over 1.7) steel_cells)))))

(defun main :vec4 (:vec2 frag)
	;the light from all round, and from the lamps near, less of that in
	;what shines
	(defq near_light (* lamp_light (+ (lamps-at lamps_x lamps_z lamps_y place (normalize facing)) (lamps-at more_x more_z lamps_y place (normalize facing)))) sky (+ sky_light near_light) shone (+ sky_light (* 0.25 near_light)))
	(defq n (normalize facing) dark (dark-at (length (- (:xz place) (:xz ball))) phase dark_from dark_to) shown (* cover (mix 1.0 dark only_dark))
		to_eye (normalize (- eye place)) reach (sun-part sun_at n sun sun_on sun_texels sun_bias)
		tint (vec3 0.0) shine 0.25 gloss 60.0 bare 0.0)
	(cond
		((is-kind (:x skin) +skin_floor)
			;the rust thick by a wall, and in spots away from one
			(defq w (texture steel (/ (:xz local) steel_cells)) eaten (ease 0.62 0.74 (+ (:y w) (* 0.42 (- 1.0 (:y skin))))))
			(setq tint (mix (mix sheet_deep sheet (:x w)) (mix blued_deep blued (:x w)) dark) bare (- 1.0 eaten) shine (* 0.5 bare) gloss 35.0
				tint (mix tint (mix (mix rust_deep rust (:z w)) (mix green_deep green (:z w)) dark) (* 0.9 eaten))))
		((is-kind (:x skin) +skin_pit)
			(defq w (texture steel (vec2 (* 0.25 (+ (:x local) (:z local))) (* 0.7 (:y local)))) dim (down-dim (:y local)) eaten (ease 0.45 0.6 (:y w)))
			(setq tint (mix (mix sheet_deep blued_deep dark) (mix (mix rust_deep rust (:z w)) (mix green_deep green (:z w)) dark) eaten))
			(return (vec4 (min (* lit_up (lit tint n to_eye sun sun_light (* sky 1.15 dim) reach 1.0 0.1 20.0)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_steel)
			(return (vec4 (min (* lit_up (+ (seam-at local n skin) (metal steel_tint n to_eye sun sun_light shone reach))) (vec3 1.0)) shown)))
		((kind-from (:x skin) +skin_silver)
			(return (vec4 (min (* lit_up (metal (if (is-kind (:x skin) +skin_gold) gold_tint silver_tint) n to_eye sun sun_light shone reach)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_ground)
			(defq w (texture steel (/ (:zx local) 9.0)))
			(setq tint (* (mix bench_deep bench (:y w)) (mix 1.0 0.6 dark)) shine 0.12 gloss 25.0))
		(:t ;worn along its slopes, and chipped here and there
			(defq w (along-it n) slope (- 1.0 (ease 0.05 0.25 (min (abs (:y n)) (- 1.0 (abs (:y n))))))
				worn (max (* (- 1.0 slope) (ease 0.3 0.42 (:y w))) (ease 0.72 0.76 (:y w))) eaten (* worn (ease 0.5 0.62 (:z w))))
			(setq tint (mix enamel enamel_pale dark) bare (* worn (- 1.0 eaten)) shine (mix 0.55 0.4 worn) gloss (mix 110.0 40.0 worn)
				tint (mix (* tint (+ 0.9 (* 0.2 (:z w)))) (mix (mix sheet_deep sheet (:x w)) (mix (mix rust_deep rust (:z w)) (mix green_deep green (:z w)) dark) eaten) worn))))
	(defq colour (lit tint n to_eye sun sun_light sky reach (* (:y skin) (ball-dim place n ball)) shine gloss))
	;what is bare shows the room
	(if (> bare 0.0) (setq colour (+ colour (* 0.35 bare (:y skin) (metal tint n to_eye sun sun_light shone reach)))))
	(vec4 (min (* lit_up colour) (vec3 1.0)) shown))
