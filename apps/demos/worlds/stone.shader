;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, a ring of standing stones, a theme's pixel shader,
; ./theme.shader: walls of rough granite, lichen on them, on worn flags with
; grass come up between, out on a plain. In the dark world the moon is on
; it, and there is a glow in the cut of the joints.
;
; Its pictures are ./bake_stone.lisp's, the flags four cells across and the
; granite two, how each leans in red and green, and how pale it is in blue,
; under a fifth a joint of the flags.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./theme.shader")

(deftexture flag :mip)
(deftexture granite :mip)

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

(defconst flag_cells 4.0 rock_cells 2.0
	flag_pale (vec3 0.66 0.6 0.49) flag_deep (vec3 0.3 0.27 0.22) grass (vec3 0.2 0.32 0.07)
	flag_night (vec3 0.3 0.34 0.4) flag_night_deep (vec3 0.09 0.1 0.13) glow (vec3 0.05 0.5 0.42)
	rock_pale (vec3 0.6 0.6 0.6) rock_deep (vec3 0.14 0.14 0.15) lichen (vec3 0.62 0.55 0.2)
	rock_night (vec3 0.36 0.4 0.46) rock_night_deep (vec3 0.03 0.035 0.05) lichen_night (vec3 0.12 0.32 0.3)
	turf (vec3 0.24 0.36 0.1) turf_night (vec3 0.03 0.07 0.08))

;where on a picture a place is, by whichever way its face looks
(defun over-it :vec2 (:vec3 at n)
	(if (> (abs (:y n)) 0.6) (:xz at) (if (> (abs (:x n)) (abs (:z n))) (:zy at) (:xy at))))

;a face's normal, leant as a picture has it
(defun leant :vec3 (:vec3 n :vec4 w :float much)
	(defq x (* much (- (:x w) 0.5)) y (* much (- (:y w) 0.5)))
	(normalize (+ n (if (> (abs (:y n)) 0.6) (vec3 x 0.0 y) (if (> (abs (:x n)) (abs (:z n))) (vec3 0.0 y x) (vec3 x y 0.0))))))

(defun main :vec4 (:vec2 frag)
	;the light from all round, and from the lamps near, less of that in
	;what shines
	(defq near_light (* lamp_light (+ (lamps-at lamps_x lamps_z lamps_y place (normalize facing)) (lamps-at more_x more_z lamps_y place (normalize facing)))) sky (+ sky_light near_light) shone (+ sky_light (* 0.25 near_light)))
	(defq n (normalize facing) dark (dark-at (length (- (:xz place) (:xz ball))) phase dark_from dark_to) shown (* cover (mix 1.0 dark only_dark))
		to_eye (normalize (- eye place)) reach (sun-part sun_at n sun sun_on sun_texels sun_bias) at (over-it local n)
		tint (vec3 0.0) bent n shine 0.05 gloss 14.0 lit_joint 0.0)
	(cond
		((is-kind (:x skin) +skin_floor)
			(defq w (texture flag (/ at flag_cells)) face (ease 0.12 0.26 (:z w)) own (clamp (/ (- (:z w) 0.22) 0.6) 0.0 1.0) moss (ease 0.5 0.75 (noise2 (* at 1.1))) blade (noise2 (* at 40.0)))
			(setq bent (leant n w 1.6) lit_joint (* dark (- 1.0 face) (ease 0.35 0.7 (noise2 (+ (vec2 5.0 9.0) (* at 0.9)))))
				tint (mix (mix (* grass (+ 0.3 (* 0.9 blade))) (mix (mix flag_deep flag_pale own) (* grass 1.2) (* 0.35 moss)) face)
					(mix (* flag_night_deep 0.3) (mix flag_night_deep flag_night own) face) dark)))
		((is-kind (:x skin) +skin_pit)
			;rock down to nothing
			(defq w (texture granite (/ (vec2 (+ (:x local) (:z local)) (:y local)) rock_cells)) down (down-dim (:y local)))
			(return (vec4 (min (* lit_up (lit (* down (mix (mix rock_deep rock_pale (:z w)) (mix rock_night_deep rock_night (:z w)) dark)) (leant n w 1.5) to_eye
				sun sun_light (* sky 1.15) reach 1.0 0.04 12.0)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_steel)
			(return (vec4 (min (* lit_up (+ (seam-at local n skin) (metal steel_tint n to_eye sun sun_light shone reach))) (vec3 1.0)) shown)))
		((kind-from (:x skin) +skin_silver)
			(return (vec4 (min (* lit_up (metal (if (is-kind (:x skin) +skin_gold) gold_tint silver_tint) n to_eye sun sun_light shone reach)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_ground)
			(defq blade (noise2 (* at (vec2 34.0 21.0))) patch (noise2 (* at 1.7)))
			(setq tint (* (mix turf turf_night dark) (+ 0.45 (* 0.6 blade)) (+ 0.7 (* 0.5 patch)))))
		(:t ;a standing stone, lichen in patches on it, more of it on its top
			(defq w (texture granite (/ at rock_cells)) spot (ease (if (> (:y n) 0.6) 0.56 0.62) 0.72 (+ (* 0.7 (noise2 (* at 3.1))) (* 0.3 (noise2 (* at 17.0))))))
			(setq bent (leant n w 2.4) tint (mix (mix (mix rock_deep rock_pale (:z w)) (* lichen (+ 0.4 (* 0.7 (:z w)))) (* 0.8 spot))
				(mix (mix rock_night_deep rock_night (:z w)) lichen_night (* 0.7 spot)) dark))))
	(defq colour (+ (lit tint bent to_eye sun sun_light sky reach (* (:y skin) (ball-dim place n ball)) shine gloss) (* glow lit_joint)))
	(vec4 (min (* lit_up colour) (vec3 1.0)) shown))
