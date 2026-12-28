;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, a yard of brick, a theme's pixel shader, ./theme.shader: walls of
; red brick on a pavement of pale setts, a coping of stone on the wall all
; round. In the dark world it has rained: what is low is wet and shows the
; street's lights.
;
; Its picture is data/brick.cpm, ./bake_brick.lisp's, eight bricks across,
; how each leans in red and green, and how pale it is in blue, under a
; quarter the mortar.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./theme.shader")

(deftexture brick :mip)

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

(defconst yard_cells 4.0 wall_cells 1.9
	sett (vec3 0.7 0.67 0.61) sett_deep (vec3 0.36 0.35 0.34) joint (vec3 0.2 0.19 0.17)
	wet (vec3 0.17 0.2 0.27) wet_deep (vec3 0.05 0.06 0.1) joint_wet (vec3 0.02 0.025 0.04)
	red (vec3 0.68 0.27 0.16) red_deep (vec3 0.34 0.1 0.07) mortar (vec3 0.66 0.6 0.5)
	plum (vec3 0.34 0.22 0.4) plum_deep (vec3 0.12 0.07 0.18) mortar_dark (vec3 0.3 0.34 0.46)
	coping (vec3 0.62 0.59 0.53) coping_dark (vec3 0.26 0.3 0.42))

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
		tint (vec3 0.0) bent n shine 0.08 gloss 20.0 pool 0.0)
	(cond
		((is-kind (:x skin) +skin_floor)
			(defq w (texture brick (/ at yard_cells)) face (ease 0.2 0.32 (:z w)) own (clamp (/ (- (:z w) 0.35) 0.65) 0.0 1.0) low (noise2 (* at 1.3)))
			;where it is low the wet stands, over the joints too
			(setq pool (* dark (ease 0.52 0.66 low)) bent (leant n w (mix 1.1 0.05 pool))
				tint (* (+ 0.85 (* 0.3 low)) (mix (mix joint (mix sett_deep sett own) face) (mix joint_wet (mix wet_deep wet own) face) dark))
				shine (mix 0.08 0.5 dark) gloss (mix 20.0 70.0 dark)))
		((is-kind (:x skin) +skin_pit)
			;courses of brick as big as the setts, gone into the dark on the way down
			(defq w (texture brick (/ (vec2 (+ (:x local) (:z local)) (:y local)) yard_cells)) face (ease 0.2 0.32 (:z w)) down (down-dim (:y local)))
			(return (vec4 (min (* lit_up (lit (* down (mix (mix (* 0.6 red_deep) (mix red_deep red (:z w)) face) (mix (* 0.6 plum_deep) (mix plum_deep plum (:z w)) face) dark)) (leant n w 0.5) to_eye
				sun sun_light (* sky 1.3) reach 1.0 0.05 15.0)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_steel)
			(return (vec4 (min (* lit_up (+ (seam-at local n skin) (metal steel_tint n to_eye sun sun_light shone reach))) (vec3 1.0)) shown)))
		((kind-from (:x skin) +skin_silver)
			(return (vec4 (min (* lit_up (metal (if (is-kind (:x skin) +skin_gold) gold_tint silver_tint) n to_eye sun sun_light shone reach)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_ground)
			(defq w (texture brick (/ at 5.0)) face (ease 0.2 0.32 (:z w)))
			(setq bent (leant n w 0.8) tint (* 0.55 (mix (mix joint sett_deep face) (mix joint_wet wet_deep face) dark))))
		((and (is-kind (:x skin) +skin_frame) (> (:y n) 0.3))
			(defq grit (noise2 (* at 23.0)) stone (noise2 (* at 3.0)))
			(setq tint (* (mix coping coping_dark dark) (+ 0.75 (* 0.25 grit) (* 0.2 stone)))))
		(:t ;the courses go along a wall, whichever way that runs
			(if (and (> (:y n) 0.6) (> (:z skin) 0.5)) (setq at (:yx at)))
			(defq w (texture brick (+ (/ at wall_cells) (vec2 0.0 0.031))) face (ease 0.2 0.32 (:z w)) own (clamp (/ (- (:z w) 0.35) 0.65) 0.0 1.0))
			(setq bent (if (> (:y n) 0.6) n (leant n w 1.2)) tint (mix (mix mortar (mix red_deep red own) face) (mix mortar_dark (mix plum_deep plum own) face) dark))))
	(defq colour (lit tint bent to_eye sun sun_light sky reach (* (:y skin) (ball-dim place n ball)) shine gloss))
	(if (> pool 0.0) (setq colour (+ colour (* 0.28 pool (:y skin) (metal (vec3 0.6 0.7 0.9) bent to_eye sun sun_light shone reach)))))
	(vec4 (min (* lit_up colour) (vec3 1.0)) shown))
