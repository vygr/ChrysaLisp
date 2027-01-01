;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A sector of Low Water, its pixel shader: wet concrete, painted and bare
; steel, rusted pipes and standing water, by what kinds.inc says a face is,
; lit by the four lamps nearest its mesh, lib/gpu/shaders/lamps.shader, and
; seen through the damp.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")
(import "lib/gpu/shaders/lamps.shader")
(import "lib/gpu/shaders/kind.shader")
(import "./kinds.inc")

;where the eye is, the damp's colour, the light there is with no lamp, and
;the colour of the concrete and of the paint, each sector's own
(definput :vec3 eye haze round_light concrete paint)
(definput :float clock damp)
(definput :vec4 lamp0 lamp1 lamp2 lamp3)
(definput :vec3 tone0 tone1 tone2 tone3)

(defvarying :vec3 place stood facing)
(defvarying :float stuff length_along)

(defconst steel_tint (vec3 0.30 0.32 0.34) rust_tint (vec3 0.30 0.14 0.06) stripe_pale (vec3 0.80 0.58 0.08) stripe_dark (vec3 0.05 0.05 0.05)
	water_tint (vec3 0.015 0.05 0.055) lamp_glow (vec3 1.5 1.6 1.55) screen_glow (vec3 0.25 1.0 0.7) pipe_tint (vec3 0.34 0.22 0.13))

;a lamp seen in a shine: the way the eye's ray goes off it against the way to
;the lamp, fading out as its light does
(defun glint :vec3 (:vec4 l :vec3 tone p r :float gloss)
	(defq v (- (:xyz l) p) dd (dot v v) left (max (- 1.0 (/ dd (max (* (:w l) (:w l)) 0.001))) 0.0))
	(* tone (* left (pow (max (dot r (/ v (sqrt (max dd 0.0001)))) 0.0) gloss))))

(defun main :vec4 (:vec2 frag)
	(defq n (normalize facing) away (length (- place eye)) d (/ (- place eye) away)
		;a face's own across and up, whichever way it lies
		lies (> (abs (:y n)) 0.7)
		uv (if lies (:xz stood) (vec2 (+ (* (:x stood) (abs (:z n))) (* (:z stood) (abs (:x n)))) (:y stood)))
		;the finest grain goes as it is further off
		near (clamp (- 1.3 (* away 0.1)) 0.0 1.0)
		rough (noise3 (* stood 1.7)) grain (mix 0.5 (noise3 (* stood 23.0)) near)
		tint concrete gloss 20.0 shine 0.05 glow (vec3 0.0))
	(cond
		((kind-to stuff +stuff_ceiling)
			;cast in slabs, a seam round each, rain down the walls, and a mark
			;where the water has stood
			(defq slab (if lies (vec2 0.3333 0.3333) (vec2 0.3333 0.625)) cell (fract (+ (* uv slab) (vec2 0.5 0.0)))
				edge (min (min (:x cell) (- 1.0 (:x cell))) (min (:y cell) (- 1.0 (:y cell)))) seam (ease 0.002 0.008 edge)
				stain (if lies (fbm2 (* uv 0.6)) (fbm2 (* uv (vec2 1.9 0.22))))
				stood_wet (- 1.0 (ease 0.55 0.8 (+ (:y stood) (* 0.25 rough)))))
			(setq tint (* concrete (* (+ 0.55 (* 0.5 stain) (* 0.22 grain)) (+ 0.45 (* 0.55 seam)))))
			(if (is-kind stuff +stuff_floor)
				(progn
					;wet where it is low
					(defq wet (ease 0.42 0.62 (fbm2 (* uv 0.45))))
					(setq tint (* tint (- 0.9 (* 0.5 wet))) shine (+ 0.06 (* 0.55 wet)) gloss (mix 18.0 140.0 wet)))
				(setq tint (* tint (mix (vec3 1.0) (vec3 0.42 0.50 0.44) stood_wet)) shine (+ 0.04 (* 0.16 stood_wet)))))
		((is-kind stuff +stuff_walkway)
			;tread plate, its studs leaning one way and the other
			(defq cell (fract (* uv 9.0)) flip (if (> (fract (* 0.5 (+ (floor (* 9.0 (:x uv))) (floor (* 9.0 (:y uv)))))) 0.25) 1.0 -1.0)
				c (- cell (vec2 0.5)) stud (* near (- 1.0 (ease 0.05 0.12 (abs (+ (:x c) (* flip (:y c)))))) (- 1.0 (ease 0.25 0.4 (length c)))))
			(setq tint (* steel_tint (+ 0.55 (* 0.35 rough) (* 0.5 stud))) shine 0.35 gloss 30.0))
		((is-kind stuff +stuff_water)
			;ripples, two fields of noise going past each other
			(defq p (* uv 2.6) t (* clock 0.55) e 0.08
				h (+ (noise2 (+ p (vec2 t (* 0.6 t)))) (noise2 (- (* p 1.7) (vec2 (* 0.7 t) t))))
				hx (+ (noise2 (+ p (vec2 (+ t e) (* 0.6 t)))) (noise2 (- (+ (* p 1.7) (vec2 (* 1.7 e) 0.0)) (vec2 (* 0.7 t) t))))
				hy (+ (noise2 (+ p (vec2 t (+ (* 0.6 t) e)))) (noise2 (- (+ (* p 1.7) (vec2 0.0 (* 1.7 e))) (vec2 (* 0.7 t) t)))))
			(setq n (normalize (vec3 (* -0.9 (- hx h)) 1.0 (* -0.9 (- hy h)))) tint water_tint shine 1.3 gloss 90.0))
		((is-kind stuff +stuff_lamp) (setq glow lamp_glow))
		((is-kind stuff +stuff_screen)
			(setq tint (vec3 0.02) glow (* screen_glow (+ 0.10 (* 0.55 (ease 0.54 0.56 (noise2 (vec2 (* 14.0 (+ (:x stood) (:z stood))) (floor (+ (* 18.0 (:y stood)) (floor (* clock 1.5))))))))))))
		((is-kind stuff +stuff_hazard)
			(defq band (ease 0.22 0.28 (abs (- (fract (* 2.2 (+ (:x stood) (:y stood) (:z stood)))) 0.5))))
			(setq tint (mix (* (mix stripe_dark stripe_pale band) (+ 0.6 (* 0.5 grain))) rust_tint (* 0.7 (ease 0.62 0.74 (+ (* 0.7 rough) (* 0.3 grain))))) shine 0.15))
		((is-kind stuff +stuff_pipe) (setq tint (* (mix pipe_tint rust_tint rough) (+ 0.6 (* 0.6 grain))) shine 0.15))
		((is-kind stuff +stuff_paint)
			(defq bare (ease 0.66 0.74 (+ (* 0.65 rough) (* 0.35 grain))))
			(setq tint (mix (* paint (+ 0.7 (* 0.4 grain))) rust_tint (* 0.8 bare)) shine 0.22 gloss 30.0))
		(:t (setq tint (* steel_tint (+ 0.5 (* 0.5 grain) (* 0.2 rough))) shine 0.5 gloss 40.0)))
	(defq r (reflect d n) edge (pow (- 1.0 (max 0.0 (- (dot n d)))) 5.0)
		lit (+ (* round_light (+ 0.75 (* 0.25 (:y n)))) (lamps-four lamp0 lamp1 lamp2 lamp3 tone0 tone1 tone2 tone3 place n))
		shines (+ (glint lamp0 tone0 place r gloss) (glint lamp1 tone1 place r gloss) (glint lamp2 tone2 place r gloss) (glint lamp3 tone3 place r gloss))
		col (+ (* tint lit) (* (* shine (+ 0.35 edge)) (+ shines (* 0.8 haze))) glow)
		seen (mix haze col (exp (- (* away damp)))))
	;brought under 1, the bright the more
	(vec4 (pow (/ (* 1.25 seen) (+ (vec3 1.0) (* 0.6 seen))) (vec3 0.85)) 1.0))
