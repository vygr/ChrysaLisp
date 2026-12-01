;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; How Drive's world looks, functions and constants for its shaders
; to import: where the haze begins and is whole, and a surface lit by
; the day, lib/gpu/day.inc, the light on it and the sky's from above,
; and gone into the haze far off; and by night by the car's headlights,
; a beam wide and low down the road, nearest brightest.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/drive/land.shader")

(defconst haze_near 900.0)
(defconst haze_far 7000.0)

;the headlights, two lamps either side of the car's middle, each a round
;beam: how far either side the lamps are, how wide a beam is, as the
;tangent of its angle, how far below level its middle is and how far out
;either way each is turned, so the two overlap in the middle; how far
;they reach before they are a half, how bright, and their colour; how
;far out of a beam's middle, of its edge, it starts to soften, and its
;hot middle's size, so each makes a pool with soft edges, brightest in
;its middle
(defconst lamp_apart 0.75)
(defconst lamp_cone 0.3)
(defconst lamp_dip 0.045)
(defconst lamp_toe 0.03)
(defconst lamp_reach 60.0)
(defconst lamp_bright 2.0)
(defconst lamp_colour (vec3 1.0 0.94 0.80))
(defconst lamp_soft 0.25)
(defconst lamp_hot 0.5)

;how much of one lamp's round beam lights a place, d from the lamp, the
;lamp turned out by toe
(defun lamp-beam :float (:vec3 d way side up :float toe)
	(defq f (dot d way))
	(if (< f 0.5) (return 0.0))
	(defq x (- (/ (dot d side) f) toe) y (+ (/ (dot d up) f) lamp_dip)
		e (/ (length (vec2 x y)) lamp_cone)
		beam (- 1.0 (ease lamp_soft 1.0 e)) hot (- 1.0 (ease 0.0 lamp_hot e)))
	(+ (* 0.65 beam) (* 0.35 hot)))

;the light of the headlights on a face at a place: where the middle of
;the two lamps is, the way they point, their right and up, and how much
;they are on. The road down the beams is met nearly flat, so how square
;on a face is counts for less than it would, or the light would end a few
;metres out
(defun lamp-light :vec3 (:vec3 place facing lamp way side up :float on)
	(if (< on 0.01) (return (vec3 0.0)))
	(defq d (- place lamp) apart (* side lamp_apart)
		both (+ (lamp-beam (+ d apart) way side up (- lamp_toe)) (lamp-beam (- d apart) way side up lamp_toe)))
	(if (< both 0.001) (return (vec3 0.0)))
	(defq far (length d) r (/ far lamp_reach) fall (/ lamp_bright (+ 1.0 (* r r)))
		face (pow (max (/ (dot facing d) (- far)) 0.0) 0.35))
	(* lamp_colour (* on both face fall)))

;a colour on a face lit by the light from the way to it, as much of it
;as reaches it, seen, of the sun's map, lib/gpu/shaders/sun.shader, the
;sky's from above, greyed a little, more on a face that looks up, the
;land's thrown back onto a face that does not, and any more, the
;headlights', and into the haze by fade
(defun lit-seen :vec3 (:vec3 colour facing way light sky haze :float fade :vec3 more :float seen)
	(defq sun (* seen (max (dot facing way) 0.0)) up (+ 0.55 (* 0.45 (:y facing)))
		grey (mix (vec3 (dot sky (vec3 0.3 0.59 0.11))) sky 0.4))
	(defq all (+ (* light (* 0.9 sun)) (* grey (* 0.7 up)))
		;the light thrown back off the land onto a face that does not look up
		bounce (* light (* 0.22 (- 1.0 (max (:y facing) 0.0)))))
	(setq all (+ all bounce))
	(setq all (+ all (vec3 0.05) more))
	(mix (* colour all) haze fade))

;as (lit-seen), all of the light reaching it
(defun lit :vec3 (:vec3 colour facing way light sky haze :float fade :vec3 more)
	(lit-seen colour facing way light sky haze fade more 1.0))

