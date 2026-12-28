;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the moon, a theme's pixel shader, ./theme.shader: walls of white
; panels, gold foil down their sides, on grey dust with craters in it. The
; light all round is little, there being no air. In the dark world the
; Earth's light is on it, and the panels have small lamps of their own.
;
; Its picture is the ring of stones' rock, data/granite.cpm, for the dust.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./theme.shader")

(deftexture granite :mip)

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

(defconst dust_cells 2.5
	dust (vec3 0.62 0.61 0.59) dust_deep (vec3 0.27 0.265 0.26) dust_night (vec3 0.27 0.32 0.42) dust_night_deep (vec3 0.06 0.075 0.12)
	panel (vec3 0.9 0.9 0.88) panel_night (vec3 0.3 0.36 0.48) foil (vec3 1.0 0.66 0.2) foil_night (vec3 0.5 0.42 0.4) lamp_amber (vec3 1.6 0.8 0.15))

;where on a picture a place is, by whichever way its face looks
(defun over-it :vec2 (:vec3 at n)
	(if (> (abs (:y n)) 0.6) (:xz at) (if (> (abs (:x n)) (abs (:z n))) (:zy at) (:xy at))))

;a face's normal, leant as a picture has it
(defun leant :vec3 (:vec3 n :vec4 w :float much)
	(defq x (* much (- (:x w) 0.5)) y (* much (- (:y w) 0.5)))
	(normalize (+ n (if (> (abs (:y n)) 0.6) (vec3 x 0.0 y) (if (> (abs (:x n)) (abs (:z n))) (vec3 0.0 y x) (vec3 x y 0.0))))))

;the crater there may be in a cell of a lattice, as how the ground leans,
;east and south, and how deep it is there, 0 to 1
(defun crater :vec3 (:vec2 at)
	(defq i (floor at) own (lattice2 i) p (- at i (vec2 (+ 0.42 (* 0.16 (lattice2 (+ i (vec2 17.0 5.0))))) (+ 0.42 (* 0.16 (lattice2 (+ i (vec2 3.0 41.0))))))) big (+ 0.12 (* 0.16 own)) far (length p) r (/ far big)
		s (- (* (ease 0.95 1.1 r) (- 1.0 (ease 1.1 1.8 r)) 0.7) (* r (- 1.0 (ease 0.8 1.0 r)))) there (if (> own 0.4) 1.0 0.0))
	(* there (vec3 (* (/ s (+ far 0.001)) p) (- 1.0 (ease 0.3 1.0 r)))))

(defun main :vec4 (:vec2 frag)
	;the light from all round, and from the lamps near, less of that in
	;what shines
	(defq near_light (* lamp_light (+ (lamps-at lamps_x lamps_z lamps_y place (normalize facing)) (lamps-at more_x more_z lamps_y place (normalize facing)))) sky (+ sky_light near_light) shone (+ sky_light (* 0.25 near_light)))
	(defq n (normalize facing) dark (dark-at (length (- (:xz place) (:xz ball))) phase dark_from dark_to) shown (* cover (mix 1.0 dark only_dark))
		to_eye (normalize (- eye place)) reach (sun-part sun_at n sun sun_on sun_texels sun_bias) at (over-it local n)
		tint (vec3 0.0) bent n shine 0.02 gloss 8.0 own_light (vec3 0.0) w (texture granite (/ at dust_cells)))
	;no air, so little light but the sun's own
	(setq sky (+ near_light (* 0.62 sky_light)))
	(cond
		((is-kind (:x skin) +skin_floor)
			(defq c (+ (crater (* at 0.55)) (* 0.8 (crater (+ (vec2 3.7 9.1) (* at 1.45))))) fine (noise2 (* at 31.0)))
			(setq bent (normalize (+ (leant n w 0.7) (vec3 (:x c) 0.0 (:y c))))
				tint (* (- 1.0 (* 0.3 (:z c))) (+ 0.86 (* 0.28 fine)) (mix (mix dust_deep dust (+ 0.35 (* 0.6 (:z w)))) (mix dust_night_deep dust_night (+ 0.3 (* 0.7 (:z w)))) dark))))
		((is-kind (:x skin) +skin_pit)
			(return (vec4 (min (* lit_up (lit (* (down-dim (:y local)) (mix (mix dust_deep dust (:z w)) (mix dust_night_deep dust_night (:z w)) dark)) (leant n w 1.3) to_eye
				sun sun_light sky reach 1.0 0.02 8.0)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_steel)
			(return (vec4 (min (* lit_up (+ (seam-at local n skin) (metal steel_tint n to_eye sun sun_light shone reach))) (vec3 1.0)) shown)))
		((kind-from (:x skin) +skin_silver)
			(return (vec4 (min (* lit_up (metal (if (is-kind (:x skin) +skin_gold) gold_tint silver_tint) n to_eye sun sun_light shone reach)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_ground)
			(defq c (crater (* at 0.3)))
			(setq bent (normalize (+ (leant n w 0.7) (vec3 (:x c) 0.0 (:y c)))) tint (* (- 1.0 (* 0.3 (:z c))) 0.8 (mix (mix dust_deep dust (:z w)) (mix dust_night_deep dust_night (:z w)) dark))))
		((> (:y n) 0.6)
			;a panel, two to a cell, screwed down at its ends
			(defq run (if (> (:z skin) 0.5) (:z local) (:x local)) off (abs (- (fract (* 2.0 run)) 0.5)) joint (ease 0.46 0.485 off) one (floor (* 2.0 run)))
			(setq shine 0.25 gloss 30.0 tint (* (- 1.0 (* 0.75 joint)) (+ 0.9 (* 0.12 (lattice2 (vec2 one 4.0)))) (mix panel panel_night dark))
				own_light (* dark (- 1.0 (ease 0.03 0.05 off)) (if (> (lattice2 (vec2 one 8.0)) 0.55) 1.0 0.0) lamp_amber)))
		(:t ;foil, crumpled in flat bits
			(defq q (* at 13.0) i (floor q) f (- q i) half (if (> (+ (:x f) (:y f)) 1.0) 7.0 0.0) a (- (lattice2 (+ i (vec2 half 1.0))) 0.5) b (- (lattice2 (+ i (vec2 2.0 (+ half 5.0)))) 0.5))
			(setq bent (normalize (+ n (* 0.9 (vec3 a b (- a b))))))
			(return (vec4 (min (* lit_up (+ (* 0.25 near_light foil) (metal (mix foil foil_night dark) bent to_eye sun sun_light shone reach))) (vec3 1.0)) shown))))
	(defq colour (+ own_light (lit tint bent to_eye sun sun_light sky reach (* (:y skin) (ball-dim place n ball)) shine gloss)))
	(vec4 (min (* lit_up colour) (vec3 1.0)) shown))
