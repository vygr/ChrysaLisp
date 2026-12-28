;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, a jungle, a theme's pixel shader, ./theme.shader: walls of bamboo,
; laid one cane on another and lashed, on a floor of fallen leaves with
; roots over it and moss come up through it. In the dark world the roots and
; the toadstools on them glow.
;
; Its picture is the garden's hedge, data/leaves.cpm, for what has fallen.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./theme.shader")

(deftexture leaves :mip)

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

(defconst litter_cells 2.3 canes 7.0
	litter (vec3 0.56 0.36 0.15) litter_deep (vec3 0.09 0.06 0.03) moss (vec3 0.3 0.52 0.1) moss_deep (vec3 0.03 0.1 0.02) root (vec3 0.4 0.27 0.17)
	litter_night (vec3 0.15 0.25 0.3) litter_night_deep (vec3 0.012 0.025 0.05) moss_night (vec3 0.08 0.34 0.3)
	cane (vec3 0.82 0.72 0.28) cane_green (vec3 0.46 0.62 0.2) cane_night (vec3 0.2 0.36 0.4) lash (vec3 0.3 0.18 0.09)
	vein (vec3 0.03 0.75 0.6) cap_glow (vec3 0.75 0.2 0.95))

;where on a picture a place is, by whichever way its face looks
(defun over-it :vec2 (:vec3 at n)
	(if (> (abs (:y n)) 0.6) (:xz at) (if (> (abs (:x n)) (abs (:z n))) (:zy at) (:xy at))))

;a face's normal, leant as a picture has it
(defun leant :vec3 (:vec3 n :vec4 w :float much)
	(defq x (* much (- (:x w) 0.5)) y (* much (- (:y w) 0.5)))
	(normalize (+ n (if (> (abs (:y n)) 0.6) (vec3 x 0.0 y) (if (> (abs (:x n)) (abs (:z n))) (vec3 0.0 y x) (vec3 x y 0.0))))))

;a toadstool, if a cell of a lattice has one: how far out on it a place is,
;0 its middle to 1 its edge, or over
(defun toadstool :float (:vec2 at)
	(defq i (floor at) p (- at i (vec2 (+ 0.3 (* 0.4 (lattice2 i))) (+ 0.3 (* 0.4 (lattice2 (+ i (vec2 17.0 5.0))))))))
	(if (> (lattice2 (+ i (vec2 29.0 11.0))) 0.8) (/ (length p) (+ 0.12 (* 0.13 (lattice2 (+ i (vec2 3.0 41.0)))))) 9.0))

(defun main :vec4 (:vec2 frag)
	;the light from all round, and from the lamps near, less of that in
	;what shines
	(defq near_light (* lamp_light (+ (lamps-at lamps_x lamps_z lamps_y place (normalize facing)) (lamps-at more_x more_z lamps_y place (normalize facing)))) sky (+ sky_light near_light) shone (+ sky_light (* 0.25 near_light)))
	(defq n (normalize facing) dark (dark-at (length (- (:xz place) (:xz ball))) phase dark_from dark_to) shown (* cover (mix 1.0 dark only_dark))
		to_eye (normalize (- eye place)) reach (sun-part sun_at n sun sun_on sun_texels sun_bias) at (over-it local n)
		tint (vec3 0.0) bent n shine 0.05 gloss 16.0 own_light (vec3 0.0))
	(cond
		((is-kind (:x skin) +skin_floor)
			(defq w (texture leaves (/ at litter_cells)) green (ease 0.5 0.75 (noise2 (* at 0.9))) hue (noise2 (* at 3.7)) line (abs (- (noise2 (+ (vec2 11.0 4.0) (* at 0.95))) 0.5))
				on_root (- 1.0 (ease 0.018 0.034 line)) by_root (- 1.0 (ease 0.03 0.1 line)) t (toadstool (* at 1.35)) cap (- 1.0 (ease 0.9 1.0 t)))
			(setq bent (leant n w (mix 1.5 0.4 on_root))
				tint (mix (mix (mix litter_deep litter (:z w)) (mix moss_deep moss (:z w)) green) (mix litter_night_deep (mix litter_night moss_night green) (:z w)) dark)
				tint (* tint (mix (vec3 0.8 0.85 0.9) (vec3 1.25 0.95 0.8) hue) (- 1.0 (* 0.5 by_root)))
				tint (mix tint (* root (+ 0.6 (* 0.8 (noise2 (* at 25.0)))) (mix 1.0 0.3 dark)) on_root)
				tint (mix tint (* (if (< (noise2 (* at 27.0)) 0.68) (vec3 0.85 0.12 0.07) (vec3 1.0 0.95 0.85)) (mix 1.0 0.3 dark)) cap)
				own_light (* dark (+ (* 0.45 vein on_root (noise2 (+ (* at 2.0) (vec2 (* 0.4 seconds) 0.0)))) (* 0.75 cap_glow cap (+ 0.4 (* 0.6 t))) (* 0.12 cap_glow (- 1.0 (ease 1.0 3.0 t)))))))
		((is-kind (:x skin) +skin_pit)
			(defq q (vec2 (+ (:x local) (:z local)) (:y local)) clod (noise2 (* q 6.0)) hang (ease 0.62 0.8 (noise2 (* q (vec2 11.0 1.3)))))
			(return (vec4 (min (* lit_up (+ (* dark hang 0.4 vein (down-dim (:y local))) (lit (mix (* (+ 0.6 clod) (mix litter_deep litter_night_deep dark) 2.0) (mix moss moss_night dark) (* 0.7 hang)) n to_eye
				sun sun_light (* sky 1.15 (down-dim (:y local))) reach 1.0 0.05 12.0))) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_steel)
			(return (vec4 (min (* lit_up (+ (seam-at local n skin) (metal steel_tint n to_eye sun sun_light shone reach))) (vec3 1.0)) shown)))
		((kind-from (:x skin) +skin_silver)
			(return (vec4 (min (* lit_up (metal (if (is-kind (:x skin) +skin_gold) gold_tint silver_tint) n to_eye sun sun_light shone reach)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_ground)
			(defq w (texture leaves (/ at 1.7)))
			(setq bent (leant n w 1.2) tint (* 0.7 (mix (mix moss_deep moss (:z w)) (mix litter_night_deep moss_night (:z w)) dark))))
		(:t ;canes, laid along, a ring round each now and then, lashed by the post
			(defq over (> (abs (:y n)) 0.6) east (< (:z skin) 0.5) run (if over (if east (:x local) (:z local)) (:x at)) off (* canes (if over (if east (:z local) (:x local)) (:y at)))
				one (floor off) side (* 2.0 (- off one 0.5)) own (lattice2 (vec2 one 6.0)) ring (abs (- (fract (+ (* 1.6 run) own)) 0.5)) node (- 1.0 (ease 0.02 0.035 ring))
				tied (- 1.0 (ease 0.05 0.07 (abs (- (abs (- (fract run) 0.5)) 0.36)))) round_it (sqrt (max 0.0 (- 1.0 (* 0.85 side side)))) streak (noise2 (vec2 (* 5.0 run) (* 9.0 off))))
			(setq bent (normalize (+ n (* 0.9 side (if over (if east (vec3 0.0 0.0 1.0) (vec3 1.0 0.0 0.0)) (vec3 0.0 1.0 0.0))))) shine 0.35 gloss 28.0
				tint (* round_it (- 1.0 (* 0.45 node)) (+ 0.75 (* 0.4 streak)) (mix (mix cane cane_green (ease 0.35 0.75 own)) cane_night dark))
				tint (mix tint (* lash (+ 0.5 (noise2 (vec2 (* 60.0 run) (* 2.0 off)))) (mix 1.0 0.4 dark)) tied))))
	(defq colour (+ own_light (lit tint bent to_eye sun sun_light sky reach (* (:y skin) (ball-dim place n ball)) shine gloss)))
	(vec4 (min (* lit_up colour) (vec3 1.0)) shown))
