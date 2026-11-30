;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The land, a pixel shader. It goes with land_vertex.shader.
;
; Grass, its green wandering by a noise, rock where it is steep, the
; verge by the road a shorter, paler grass, and the gravel of the
; traps, grit of a fine noise; lit by the day, look.shader. Near the
; eye the face is made rough by a fine noise, a bump, tufts and clumps
; of grass, finer on the gravel, its slope across the face tilting
; the face, as Flight's land; further off it fades out, where a pixel
; is wider than a tuft. Far off, past where the trees are drawn, the
; land is the dark green of the woods where they are thick.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/drive/look.shader")

;the way the light comes from, its colour, the sky above and the haze
(definput sun :vec3)
(definput daylight :vec3)
(definput above :vec3)
(definput haze :vec3)
;the headlights, where, which way, their right and up, and how much on
(definput lamp :vec3)
(definput lamp_way :vec3)
(definput lamp_side :vec3)
(definput lamp_up :vec3)
(definput lamps :float)
;how far the land's noise is moved, land.shader, for the woods far off
(definput land_shift :vec2)
(definput eye :vec3)

(defvarying place :vec3)
(defvarying facing :vec3)
(defvarying marks :vec2)
(defvarying fade :float)

(defconst grass (vec3 0.25 0.43 0.16))
(defconst meadow (vec3 0.38 0.47 0.20))
(defconst verge (vec3 0.36 0.52 0.24))
(defconst rock (vec3 0.45 0.41 0.36))
(defconst gravel (vec3 0.72 0.66 0.52))
;how far off the bump is whole and how far it is gone, how big a tuft
;is and a clump, a grit of gravel, how far a slope is measured, and how
;much the bump tilts the face
(defconst bump_near 4.0)
(defconst bump_far 45.0)
(defconst tuft 2.6)
(defconst clump 0.7)
(defconst grit 7.0)
(defconst eps 0.04)
(defconst bump_grass 0.28)
;the woods far off: their green, from how far to how far they come in
;as the trees go, and how thick the woods are from and how quickly, as
;chunk.inc places the trees
(defconst woods_green (vec3 0.12 0.24 0.08))
(defconst woods_near 500.0)
(defconst woods_far 900.0)
(defconst woods_from 0.42)
(defconst woods_gain 5.0)
(defconst bump_gravel 0.14)

;the grass's grain at a place, tufts on clumps, and the gravel's
(defun grain :float ((p :vec2) (g :float))
	(mix (+ (noise2 (* p tuft)) (* 0.6 (noise2 (* p clump)))) (noise2 (* p grit)) g))

;the face tilted by the slope of the grain across it
(defun bumped :vec3 ((p :vec2) (n :vec3) (g :float) (by :float))
	(defq gx (- (grain (+ p (vec2 eps 0.0)) g) (grain (- p (vec2 eps 0.0)) g))
		gz (- (grain (+ p (vec2 0.0 eps)) g) (grain (- p (vec2 0.0 eps)) g)))
	(normalize (- n (* (/ by (* 2.0 eps)) (vec3 gx 0.0 gz)))))

(defun main :vec4 ((frag :vec2))
	(defq n (normalize facing) p (:xz place)
		colour (mix grass meadow (fbm (* p 0.012)))
		g (clamp (* 2.0 (- (:x marks) 0.25)) 0.0 1.0)
		near (- 1.0 (ease bump_near bump_far (length (- place eye)))))
	(when (> near 0.0)
		(setq n (bumped p n g (* near (mix bump_grass bump_gravel g)))
			colour (* colour (+ 1.0 (* near 0.15 (- (noise2 (* p tuft)) 0.5))))))
	(setq colour (* colour (+ 0.85 (* 0.3 (noise2 (* p 0.4))))))
	(setq colour (mix colour rock (ease 0.82 0.7 (:y n))))
	(setq colour (mix colour verge (clamp (* 2.0 (- (:y marks) 0.25)) 0.0 1.0)))
	(setq colour (mix colour (* gravel (+ 0.8 (* 0.4 (noise2 (* p 3.0))))) g))
	(defq far (ease woods_near woods_far (length (- place eye))))
	(if (> far 0.0)
		(setq colour (mix colour woods_green
			(* far (clamp (* (- (woods p land_shift) woods_from) woods_gain) 0.0 1.0)))))
	(defq more (lamp-light place n lamp lamp_way lamp_side lamp_up lamps) light daylight)
	(vec4 (lit colour n sun light above haze fade more) 1.0))
