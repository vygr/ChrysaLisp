;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, a rainy day, a theme's pixel shader, ./theme.shader: walls as
; yellow as a raincoat, beaded with drops, on wet tarmac with a puddle in
; one cell of four or so, none where there is anything on it, and the rain falling on all of it, a ring for each
; drop. In the dark world it is still raining, and what lights the street
; is in the puddles, pink and blue.
;
; Which cells have a puddle is by whole numbers, (pool-at), as
; ./happen.inc's (happen-pool?) has it, for the splash; the two are to be
; changed together. The tarmac is the garden's gravel, data/gravel.cpm,
; made small.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./theme.shader")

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

(defconst chips 0.62
	tar (vec3 0.52 0.54 0.57) tar_deep (vec3 0.17 0.18 0.2) tar_night (vec3 0.2 0.22 0.31) tar_night_deep (vec3 0.04 0.05 0.08)
	coat (vec3 1.0 0.72 0.03) coat_deep (vec3 0.8 0.42 0.02) coat_night (vec3 0.42 0.33 0.12) coat_night_deep (vec3 0.2 0.12 0.08)
	kerb (vec3 0.5 0.52 0.54) kerb_night (vec3 0.14 0.16 0.22) pink (vec3 1.0 0.12 0.55) blue (vec3 0.05 0.65 1.0))

;where on a picture a place is, by whichever way its face looks
(defun over-it :vec2 (:vec3 at n)
	(if (> (abs (:y n)) 0.6) (:xz at) (if (> (abs (:x n)) (abs (:z n))) (:zy at) (:xy at))))

;a face's normal, leant as a picture has it
(defun leant :vec3 (:vec3 n :vec4 w :float much)
	(defq x (* much (- (:x w) 0.5)) y (* much (- (:y w) 0.5)))
	(normalize (+ n (if (> (abs (:y n)) 0.6) (vec3 x 0.0 y) (if (> (abs (:x n)) (abs (:z n))) (vec3 0.0 y x) (vec3 x y 0.0))))))

;how much of a puddle is at a place, 0 to 1, its edge so soft: its cell has
;one or not
(defun pool-at :float (:vec2 at :float edge)
	(defq i (floor at) far (length (- at i (vec2 0.5))))
	(if (< (mod (+ (* 7.0 (:x i)) (* 5.0 (:y i)) (* (:x i) (:y i)) 1100.0) 11.0) 2.5) (- 1.0 (ease 0.0 edge (- far 0.3 (* 0.16 (noise2 (* at 3.7)))))) 0.0))

;how the water leans for the drops that fall on it, one at a time in each
;cell of a lattice, each somewhere else in it, its ring going out and dying
(defun drops :vec2 (:vec2 at :float many quick wide)
	(defq p (* at many) i (floor p) t (+ (* seconds quick) (* 7.0 (lattice2 i))) turn (floor t) old (- t turn) q (+ i (vec2 (mod (* 17.0 turn) 61.0) (mod (* 29.0 turn) 53.0)))
		off (- p i (vec2 (+ 0.3 (* 0.4 (lattice2 q))) (+ 0.3 (* 0.4 (lattice2 (+ q (vec2 31.0 7.0)))))))
		far (max (length off) 0.001) ring (- far (* old wide)))
	(* (/ off far) (sin (* 44.0 ring)) (- 1.0 (ease 0.0 0.09 (abs ring))) (- 1.0 old)))

(defun main :vec4 (:vec2 frag)
	;the light from all round, and from the lamps near, less of that in
	;what shines
	(defq near_light (* lamp_light (+ (lamps-at lamps_x lamps_z lamps_y place (normalize facing)) (lamps-at more_x more_z lamps_y place (normalize facing)))) sky (+ sky_light near_light) shone (+ sky_light (* 0.25 near_light)))
	(defq n (normalize facing) dark (dark-at (length (- (:xz place) (:xz ball))) phase dark_from dark_to) shown (* cover (mix 1.0 dark only_dark))
		to_eye (normalize (- eye place)) reach (sun-part sun_at n sun sun_on sun_texels sun_bias) at (over-it local n)
		tint (vec3 0.0) bent n shine 0.25 gloss 40.0 pool 0.0 wet 0.0
		;the light of a day with no sun to speak of
		soft (* sun_light (mix 0.5 0.8 dark)) round (* sky (mix 1.35 1.1 dark)))
	(cond
		((is-kind (:x skin) +skin_floor)
			(defq w (texture gravel (/ at chips)) lean (+ (drops at 2.0 1.1 0.42) (drops (+ at (vec2 0.31 0.77)) 2.7 1.3 0.42)) small (drops at 6.0 1.9 0.3))
			;./shape.inc's +shape_used, a cell that has something on it
			(if (< (:z skin) 0.1) (setq pool (pool-at at 0.035) wet (pool-at at 0.16)))
			(setq lean (mix (* 0.35 small) lean pool)
				tint (* (- 1.0 (* 0.45 wet) (* 0.3 pool)) (mix (mix tar_deep tar (:z w)) (mix tar_night_deep tar_night (:z w)) dark))
				bent (normalize (+ (leant n w (mix 0.5 0.0 pool)) (* 0.5 (vec3 (:x lean) 0.0 (:y lean))))) shine (mix 0.3 0.9 pool) gloss (mix 30.0 90.0 pool)))
		((is-kind (:x skin) +skin_pit)
			;a drain, wet all the way down
			(defq w (texture gravel (/ (vec2 (+ (:x local) (:z local)) (:y local)) 2.0)) down (down-dim (:y local)))
			(return (vec4 (min (* lit_up (lit (* down (mix (mix tar_deep kerb (:z w)) (mix tar_night_deep kerb_night (:z w)) dark)) (leant n w 0.8) to_eye sun soft (* round 1.1) reach 1.0 0.3 30.0)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_steel)
			(return (vec4 (min (* lit_up (+ (seam-at local n skin) (metal steel_tint n to_eye sun sun_light shone reach))) (vec3 1.0)) shown)))
		((kind-from (:x skin) +skin_silver)
			(return (vec4 (min (* lit_up (metal (if (is-kind (:x skin) +skin_gold) gold_tint silver_tint) n to_eye sun sun_light shone reach)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_ground)
			(defq w (texture gravel (/ at 1.7)))
			(setq bent (leant n w 0.8) tint (* 0.8 (mix (mix tar_deep tar (:z w)) (mix tar_night_deep tar_night (:z w)) dark))))
		((and (is-kind (:x skin) +skin_frame) (> (:y n) 0.3))
			;a kerb of stones, each a cell and a half long
			(defq run (if (> (:z skin) 0.5) (:z local) (:x local)) gap (abs (- (fract (/ run 1.5)) 0.5)) w (texture gravel (/ at 0.9)))
			(setq bent (leant n w 0.5) tint (* (mix kerb kerb_night dark) (+ 0.65 (* 0.4 (:z w))) (- 1.0 (* 0.6 (ease 0.485 0.495 gap))))))
		(:t ;the coat, and the drops that stand on it
			(defq p (* at 15.0) i (floor p) own (lattice2 (+ i (vec2 9.0 27.0))) off (- p i (vec2 0.5)) bead (if (> own 0.55) (- 1.0 (ease 0.8 1.0 (/ (length off) (* 0.46 own)))) 0.0)
				fold (noise2 (* at (vec2 3.0 1.3))) lean (* bead 1.6 off))
			(setq bent (normalize (+ n (if (> (abs (:y n)) 0.6) (vec3 (:x lean) 0.0 (:y lean)) (if (> (abs (:x n)) (abs (:z n))) (vec3 0.0 (:y lean) (:x lean)) (vec3 (:x lean) (:y lean) 0.0)))))
				shine 0.75 gloss 60.0 tint (* (+ 1.0 (* 0.12 bead)) (mix (mix coat_deep coat (+ 0.35 (* 0.65 fold))) (mix coat_night_deep coat_night fold) dark)))))
	(defq colour (lit tint bent to_eye sun soft round reach (* (:y skin) (ball-dim place n ball)) shine gloss))
	(when (> pool 0.0)
		;the sky in it, and by night the signs of the street, that shake with
		;each ring
		(defq shook (+ (:x at) (* 0.9 (:x bent))) one (ease 0.5 0.95 (noise2 (vec2 (* 5.5 shook) (+ 4.0 (* 0.9 (:y at)))))) two (ease 0.5 0.95 (noise2 (vec2 (+ 30.0 (* 6.3 shook)) (* 1.1 (:y at)))))
			over (+ at (* 1.6 (vec2 (:x bent) (:z bent)))) cloud (ease 0.2 0.85 (+ (* 0.6 (noise2 (* 1.3 over))) (* 0.4 (noise2 (* 3.1 over))))))
		(setq colour (+ colour (* pool (+ (* (:y skin) (mix (mix (vec3 0.1 0.13 0.17) (vec3 0.5 0.56 0.62) cloud) (mix (vec3 0.015 0.02 0.05) (vec3 0.08 0.08 0.17) cloud) dark)) (* 0.8 dark (+ (* one pink) (* two blue))))))))
	(vec4 (min (* lit_up colour) (vec3 1.0)) shown))
