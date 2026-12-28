;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the wooden box, a theme's pixel shader, ./theme.shader: a tray of
; boards on a table, walls of a darker wood, all of it waxed. In the dark
; world it is the same box of other woods, a floor stained near black and
; walls of pale ash, by a cold light.
;
; Its picture is data/wood.cpm, ./bake_wood.lisp's, four cells across: the
; boards of the floor, their seams and all, in its red; one long grain, for
; the walls, in its green; and how one board differs from another in its
; blue.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./theme.shader")

(deftexture wood :mip)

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

(defconst wood_cells 4.0
	pale (vec3 0.93 0.72 0.45) honey (vec3 0.62 0.36 0.15)
	walnut (vec3 0.42 0.19 0.09) cherry (vec3 0.2 0.075 0.035)
	stain (vec3 0.13 0.15 0.24) stain_deep (vec3 0.035 0.04 0.08)
	ash (vec3 0.72 0.76 0.84) ash_deep (vec3 0.42 0.46 0.58)
	table_top (vec3 0.2 0.12 0.075) table_deep (vec3 0.08 0.045 0.03))

;the wood of a wall or the frame, its grain along it: the place across
;the grain is of whichever side is seen
(defun grain-at :vec4 (:vec3 n)
	(defq along (if (> (:z skin) 0.5) (:z local) (:x local)) over (if (> (:z skin) 0.5) (:x local) (:z local)))
	(if (< (abs (:y n)) 0.5) (setq over (+ over (:y local))))
	(texture wood (vec2 (/ along wood_cells) (+ 0.37 (/ (* over 1.7) wood_cells)))))

(defun main :vec4 (:vec2 frag)
	;the light from all round, and from the lamps near, less of that in
	;what shines
	(defq near_light (* lamp_light (+ (lamps-at lamps_x lamps_z lamps_y place (normalize facing)) (lamps-at more_x more_z lamps_y place (normalize facing)))) sky (+ sky_light near_light) shone (+ sky_light (* 0.25 near_light)))
	(defq n (normalize facing) dark (dark-at (length (- (:xz place) (:xz ball))) phase dark_from dark_to) shown (* cover (mix 1.0 dark only_dark)) tint (vec3 0.0) shine 0.25 gloss 60.0)
	(cond
		((is-kind (:x skin) +skin_floor)
			(defq w (texture wood (/ (:xz local) wood_cells)) grain (:x w) own (- (:z w) 0.5))
			(setq tint (mix (* (mix honey pale grain) (+ 1.0 (* 0.35 own))) (* (mix stain_deep stain grain) (+ 1.0 (* 0.5 own))) dark)))
		((is-kind (:x skin) +skin_pit)
			;down through the plies of it, a dark line where each is glued
			(defq ply (* (:y local) -4.5) line (abs (- (fract ply) 0.5)) odd (floor (* 2.0 (fract (* 0.5 ply))))
				w (texture wood (vec2 (* 0.25 (+ (:x local) (:z local))) (* 0.7 (:y local)))) dim (down-dim (:y local)))
			(setq tint (* (mix (mix honey pale (mix 0.15 0.85 odd)) (mix stain_deep stain (mix 0.2 0.9 odd)) dark) (+ 0.75 (* 0.5 (:y w))) (- 1.0 (* 0.6 (ease 0.42 0.49 line)))))
			(return (vec4 (min (* lit_up (lit tint n (normalize (- eye place)) sun sun_light (* sky 1.15 dim)
				(sun-part sun_at n sun sun_on sun_texels sun_bias) 1.0 0.1 20.0)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_steel)
			(return (vec4 (min (* lit_up (+ (seam-at local n skin) (metal steel_tint n (normalize (- eye place)) sun sun_light shone
				(sun-part sun_at n sun sun_on sun_texels sun_bias)))) (vec3 1.0)) shown)))
		((kind-from (:x skin) +skin_silver)
			(return (vec4 (min (* lit_up (metal (if (is-kind (:x skin) +skin_gold) gold_tint silver_tint) n (normalize (- eye place)) sun sun_light shone
				(sun-part sun_at n sun sun_on sun_texels sun_bias))) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_ground)
			(defq w (texture wood (/ (:zx local) 9.0)))
			(setq tint (* (mix table_deep table_top (:y w)) (mix 1.0 0.6 dark)) shine 0.12 gloss 25.0))
		(:t (defq w (grain-at n))
			(setq tint (mix (mix cherry walnut (:y w)) (mix ash_deep ash (:y w)) dark) shine 0.4 gloss 90.0)))
	(vec4 (min (* lit_up (lit tint n (normalize (- eye place)) sun sun_light sky
		(sun-part sun_at n sun sun_on sun_texels sun_bias) (* (:y skin) (ball-dim place n ball)) shine gloss)) (vec3 1.0)) shown))
