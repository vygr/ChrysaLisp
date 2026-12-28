;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, a geode, a theme's pixel shader, ./theme.shader: by day the rough
; of the stone, grey and brown, with cracks in it that something glints in,
; and by night it is cracked open, its floor polished agate, in bands, lit from
; within, and its walls amethyst, cut in facets that flash as the eye goes by.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./theme.shader")
(import "./gem.shader")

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

(defconst stone (vec3 0.36 0.31 0.26) stone_pale (vec3 0.52 0.47 0.4) violet (vec3 0.42 0.12 0.72) violet_pale (vec3 0.82 0.6 1.0))

;where on a picture a place is, by whichever way its face looks
(defun over-it :vec2 (:vec3 at n)
	(if (> (abs (:y n)) 0.6) (:xz at) (if (> (abs (:x n)) (abs (:z n))) (:zy at) (:xy at))))

(defun main :vec4 (:vec2 frag)
	;the light from all round, and from the lamps near, less of that in
	;what shines
	(defq near_light (* lamp_light (+ (lamps-at lamps_x lamps_z lamps_y place (normalize facing)) (lamps-at more_x more_z lamps_y place (normalize facing)))) sky (+ sky_light near_light) shone (+ sky_light (* 0.25 near_light)))
	(defq n (normalize facing) dark (dark-at (length (- (:xz place) (:xz ball))) phase dark_from dark_to) shown (* cover (mix 1.0 dark only_dark))
		to_eye (normalize (- eye place)) reach (sun-part sun_at n sun sun_on sun_texels sun_bias) at (over-it local n)
		tint (vec3 0.0) own_light (vec3 0.0) shine 0.1 gloss 20.0 bent n
		;the rough of the stone, and the cracks in it
		grain (+ (* 0.55 (noise2 (* 3.1 at))) (* 0.3 (noise2 (* 9.0 at))) (* 0.15 (noise2 (* 31.0 at)))) rock (* (mix stone stone_pale (ease 0.3 0.75 grain)) (+ 0.72 (* 0.5 grain))))
	(cond
		((is-kind (:x skin) +skin_floor)
			;by day: stone, and thin cracks with a glint of what is under it
			(defq warp (+ at (* 0.5 (vec2 (noise2 (* 1.7 at)) (noise2 (+ (* 1.7 at) (vec2 19.0 7.0)))))) c (facet-at (* 0.85 warp)) crack (- 1.0 (ease 0.012 0.045 (:x c))) deep (- 1.0 (ease 0.0 0.02 (:x c)))
				glint (* crack (glint-at (* 14.0 at) to_eye)) day (* rock (- 1.0 (* 0.55 crack))))
			;by night: agate
			(defq a (agate-at at) night (:xyz a))
			(setq tint (mix (mix day (* violet 0.5) deep) (* 0.42 night) dark)
				own_light (+ (* (- 1.0 dark) (+ (* 0.5 deep violet) (* 1.3 glint violet_pale))) (* dark (:w a) night))
				shine (mix 0.12 0.8 dark) gloss (mix 16.0 140.0 dark)
				bent (normalize (+ n (* (mix 0.5 0.02 dark) (vec3 (- (noise2 (* 7.0 at)) 0.5) 0.0 (- (noise2 (+ (* 7.0 at) (vec2 31.0))) 0.5)))))))
		((is-kind (:x skin) +skin_pit)
			;a hole in the stone, crystals all down it that shine from below
			(defq p (vec2 (* 3.0 (+ (:x local) (:z local))) (* 3.0 (:y local))) f (facet-at p) y (- (:y local)))
			(return (vec4 (min (* lit_up (+ (* rock (down-dim (* 1.6 (:y local))) sky (- 1.0 (ease 0.1 0.5 y))) (* (ease 0.05 0.6 y) (down-dim (* 0.45 (:y local))) (mix violet violet_pale (* (:y f) (:y f))) (+ 0.25 (* 0.8 (:y f)))))) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_steel)
			(return (vec4 (min (* lit_up (+ (seam-at local n skin) (metal steel_tint n to_eye sun sun_light shone reach))) (vec3 1.0)) shown)))
		((kind-from (:x skin) +skin_silver)
			(return (vec4 (min (* lit_up (metal (if (is-kind (:x skin) +skin_gold) gold_tint silver_tint) n to_eye sun sun_light shone reach)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_ground)
			(setq tint (* rock (mix 0.6 0.16 dark)) own_light (* dark 0.2 violet (ease 0.6 0.9 (noise2 (* 1.3 at))))))
		(:t ;a wall or the frame: rough by day, a line of quartz along its top,
			;and by night cut crystal, each facet leaning its own way
			(defq top (> (:y n) 0.6) f (facet-at (* (if top 7.0 5.0) (if top at (vec2 (:x at) (* 0.45 (:y at)))))) own (:y f) lean (* 0.9 (- (vec2 own (:z f)) (vec2 0.5)))
				cut (normalize (+ n (if top (vec3 (:x lean) 0.0 (:y lean)) (if (> (abs (:x n)) (abs (:z n))) (vec3 0.0 (:y lean) (:x lean)) (vec3 (:x lean) (:y lean) 0.0)))))
				edge (- 1.0 (ease 0.0 0.07 (:x f))) off (abs (- (fract (+ (if (> (:z skin) 0.5) (:x local) (:z local)) 0.5)) 0.5))
				vein (if (and top (is-kind (:x skin) +skin_wall)) (- 1.0 (ease 0.016 0.03 (+ off (* 0.02 (- (noise2 (* 9.0 at)) 0.5))))) 0.0)
				flash (pow (max (dot (- (* cut (* 2.0 (dot cut to_eye))) to_eye) sun) 0.0) 10.0))
			(setq bent (normalize (mix (+ n (* 0.6 (vec3 (- (noise2 (* 8.0 at)) 0.5) 0.0 (- (noise2 (+ (* 8.0 at) (vec2 11.0))) 0.5)))) cut dark))
				tint (mix (mix (* rock 0.8) (vec3 0.8 0.74 0.86) vein) (mix (* 0.8 violet) violet_pale (* own own)) dark)
				own_light (+ (* (- 1.0 dark) vein (glint-at (* 20.0 at) to_eye) violet_pale)
					(* dark (+ (* violet (+ 0.1 (* 0.35 own))) (* 0.35 edge violet_pale) (* 0.9 flash violet_pale))))
				shine (mix 0.08 1.0 dark) gloss (mix 14.0 60.0 dark))))
	(vec4 (min (* lit_up (+ own_light (lit tint bent to_eye sun sun_light sky reach (* (:y skin) (ball-dim place n ball)) shine gloss))) (vec3 1.0)) shown))
