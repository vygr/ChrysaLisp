;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, a party cake, a theme's pixel shader, ./theme.shader: walls of
; jelly, seen through, ./jelly_vertex.shader shakes them, on icing with
; sprinkles over it. Strawberry and orange on white by day, lime and
; blackcurrant on chocolate by night, with a glow of their own.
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

(defconst icing (vec3 0.74 0.66 0.57) chocolate (vec3 0.17 0.075 0.04) sponge (vec3 0.95 0.74 0.36) sponge_night (vec3 0.2 0.09 0.045)
	jam (vec3 0.8 0.04 0.09) cream (vec3 1.0 0.95 0.86) wafer (vec3 0.85 0.55 0.24) wafer_night (vec3 0.42 0.24 0.12))

;where on a face a place is, by whichever way it looks
(defun over-it :vec2 (:vec3 at n)
	(if (> (abs (:y n)) 0.6) (:xz at) (if (> (abs (:x n)) (abs (:z n))) (:zy at) (:xy at))))

;the jelly of a place, a pool a few cells wide of the one or the other
(defun jelly-at :vec3 (:vec2 at :float dark)
	(defq which (ease 0.44 0.56 (noise2 (+ (* 0.55 at) (vec2 11.0 5.0)))))
	(mix (mix (vec3 0.95 0.08 0.17) (vec3 1.0 0.45 0.04) which) (mix (vec3 0.28 1.0 0.12) (vec3 0.6 0.12 1.0) which) dark))

;a sprinkle's colour, by a number of its own
(defun sprinkle-at :vec3 (:float which)
	(cond
		((< which 0.2) (vec3 1.0 0.16 0.3))
		((< which 0.4) (vec3 0.1 0.6 1.0))
		((< which 0.6) (vec3 1.0 0.76 0.06))
		((< which 0.8) (vec3 0.2 0.85 0.3))
		(:t (vec3 0.98 0.42 0.8))))

;one lot of sprinkles, a short rod to most of the squares of a lattice, each
;turned its own way: its colour, and how much of one is there
(defun sprinkles :vec4 (:vec2 q)
	(defq i (floor q) a (* 6.283 (lattice2 (+ i (vec2 5.0 2.0)))) off (- q i (vec2 (+ 0.32 (* 0.36 (lattice2 i))) (+ 0.32 (* 0.36 (lattice2 (+ i (vec2 31.0 17.0)))))))
		along (+ (* (:x off) (cos a)) (* (:y off) (sin a))) across (- (* (:y off) (cos a)) (* (:x off) (sin a)))
		far (length (vec2 (max (- (abs along) 0.17) 0.0) across)))
	(vec4 (sprinkle-at (lattice2 (+ i (vec2 3.0 8.0)))) (if (> (lattice2 (+ i (vec2 13.0 41.0))) 0.3) (- 1.0 (ease 0.055 0.085 far)) 0.0)))

;the top of the cake: its colour, and how much of that is a sprinkle
(defun cake-at :vec4 (:vec2 at :float dark)
	(defq a (sprinkles (* 4.6 at)) b (sprinkles (+ (vec2 7.3 2.9) (* 4.1 (vec2 (:y at) (- (:x at))))))
		base (* (mix icing chocolate dark) (+ 0.9 (* 0.16 (noise2 (+ (* 1.6 at) (* 0.8 (vec2 (noise2 (* 2.0 at)) 0.0))))))))
	(vec4 (mix (mix base (:xyz b) (:w b)) (:xyz a) (:w a)) (max (:w a) (:w b))))

(defun main :vec4 (:vec2 frag)
	;the light from all round, and from the lamps near, less of that in
	;what shines
	(defq near_light (* lamp_light (+ (lamps-at lamps_x lamps_z lamps_y place (normalize facing)) (lamps-at more_x more_z lamps_y place (normalize facing)))) sky (+ sky_light near_light) shone (+ sky_light (* 0.25 near_light)))
	(defq n (normalize facing) dark (dark-at (length (- (:xz place) (:xz ball))) phase dark_from dark_to) shown (* cover (mix 1.0 dark only_dark))
		to_eye (normalize (- eye place)) reach (sun-part sun_at n sun sun_on sun_texels sun_bias) at (over-it local n)
		tint (vec3 0.0) bent n shine 0.1 gloss 20.0 own_light (vec3 0.0))
	(cond
		((is-kind (:x skin) +skin_floor)
			(defq c (cake-at at dark))
			;what shade there is on it is of jelly, some of the light gets by
			(setq tint (:xyz c) shine (+ 0.12 (* 0.5 (:w c)) (* 0.25 dark)) gloss 40.0
				own_light (* (:xyz c) (- 1.0 reach) 0.32 sun_light (jelly-at (:xz place) dark))))
		((is-kind (:x skin) +skin_pit)
			;cut down through it: sponge, jam, sponge, cream
			(defq y (+ (- (:y local)) (* 0.03 (noise2 (* 5.0 at)))) lay (* 2.4 y) part (fract lay) even (- (floor lay) (* 2.0 (floor (* 0.5 (floor lay)))))
				crumb (+ 0.68 (* 0.5 (noise2 (* 26.0 at)))) filling (if (> even 0.5) cream jam))
			(setq tint (if (< y 0.07) (mix icing chocolate dark) (if (> part 0.78) filling (* crumb (mix sponge sponge_night dark)))))
			(return (vec4 (min (* lit_up (lit (* (down-dim (:y local)) tint (mix 1.0 0.6 dark)) n to_eye sun sun_light sky reach 1.0 0.1 20.0)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_steel)
			(return (vec4 (min (* lit_up (+ (seam-at local n skin) (metal steel_tint n to_eye sun sun_light shone reach))) (vec3 1.0)) shown)))
		((kind-from (:x skin) +skin_silver)
			(return (vec4 (min (* lit_up (metal (if (is-kind (:x skin) +skin_gold) gold_tint silver_tint) n to_eye sun sun_light shone reach)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_ground)
			;the cloth of the table, in checks
			(defq q (fract (* 0.7 at)) c (+ (if (> (:x q) 0.5) 0.5 0.0) (if (> (:y q) 0.5) 0.5 0.0)) weave (+ 0.86 (* 0.14 (sin (* 60.0 (:x at))) (sin (* 60.0 (:y at))))))
			(setq tint (* weave (mix (mix (vec3 0.98 0.96 0.94) (vec3 0.88 0.1 0.16) c) (mix (vec3 0.2 0.22 0.34) (vec3 0.05 0.07 0.24) c) dark))))
		((is-kind (:x skin) +skin_frame)
			;wafers, pressed in squares, one after another
			(defq q (abs (- (fract (* 5.0 at)) (vec2 0.5))) bar (ease 0.36 0.44 (max (:x q) (:y q))) toast (noise2 (* 2.1 at)))
			(setq shine 0.12 tint (* (+ 0.55 (* 0.45 bar)) (+ 0.8 (* 0.35 toast)) (mix wafer wafer_night dark))))
		(:t ;jelly: what is under it seen through it, bent, and the further
			;the light has to come through it the more of it is the jelly's
			(defq hue (jelly-at (:xz place) dark) rough (vec3 (noise2 (* 3.7 at)) 0.5 (noise2 (+ (* 3.7 at) (vec2 19.0 7.0)))))
			(setq bent (normalize (+ n (* 0.3 (- rough (vec3 0.5))))))
			(defq in (normalize (- (* -1.0 to_eye) (* 0.55 bent))) on (min (/ (max (:y place) 0.0) (max (- (:y in)) 0.22)) 1.4)
				under (:xyz (cake-at (+ (:xz place) (* on (:xz in))) dark)) thick (+ 0.12 (min on 0.6))
				let_by (exp (* (- (vec3 1.04) hue) (* (mix -3.0 -4.6 dark) thick)))
				;small bubbles in it
				bq (* 7.0 (+ at (* 0.1 (:xz in)))) bi (floor bq) bo (length (- bq bi (vec2 (+ 0.3 (* 0.4 (lattice2 bi))) (+ 0.3 (* 0.4 (lattice2 (+ bi (vec2 9.0 4.0)))))))) big (* 0.16 (lattice2 (+ bi (vec2 2.0 23.0))))
				bubble (if (> (lattice2 (+ bi (vec2 7.0 1.0))) 0.55) (- 1.0 (ease 0.0 0.05 (abs (- bo big)))) 0.0)
				edge (pow (- 1.0 (max (dot bent to_eye) 0.0)) 3.0) half (normalize (+ to_eye sun))
				light (+ (* 0.95 sky) (* sun_light (+ 0.3 (* 0.45 reach)))))
			(return (vec4 (min (* lit_up (+ (* light (+ (* (mix 1.25 1.0 dark) under let_by) (* 0.17 hue (+ 0.5 thick)))) (* light hue 0.22 bubble) (* edge 0.5 shone)
				(* sun_light (+ (* 1.3 reach (pow (max (dot bent half) 0.0) 90.0)) (* 0.16 (pow (max (dot bent half) 0.0) 12.0)))) (* dark hue 0.2))) (vec3 1.0)) shown))))
	(vec4 (min (* lit_up (+ own_light (lit tint bent to_eye sun sun_light sky reach (* (:y skin) (ball-dim place n ball)) shine gloss))) (vec3 1.0)) shown))
