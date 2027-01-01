;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What things are made of, for a pixel shader to import: woods, stones with
; veins, in bands and of grains, metal that is brushed or beaten, and what is
; cut in facets, ../material_kinds.inc. Each is right through what is of it, as
; it is cut from the one block, so it needs no picture and no way to lay one,
; and a thing of any shape has it. What light does to it is the app's shader's;
; ../materials.inc has those there are by name, ivory, onyx, a ruby.
;
; A place is as the thing has it, where a grain of 1 is in so many of its
; units: a chess man is some 15 high.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")
(import "lib/gpu/material_kinds.inc")

;how many facets there are round what is cut, how far each row of them leans from the next, and a whole turn
(defconst facets 14.0 facet_lean 0.42 facet_whole "6.283185307179586")

;wood, round about y, its rings from a tree far bigger than what is cut from it: how much of its
;other colour there is, and how much of it is a pore
(defun material-wood :vec2 (:vec3 p :float own)
	(defq wood_wander (vec2 (noise3 (* p (vec3 0.11 0.012 0.11))) (noise3 (+ (* p (vec3 0.11 0.012 0.11)) 31.0)))
		wood_off (+ (:xz p) (vec2 9.0 (+ 4.0 (* 3.0 (fract (* own 0.37))))) (* 3.0 wood_wander)) wood_out (length wood_off)
		wood_ring (+ (* 0.9 wood_out) (* 1.6 (noise3 (vec3 (* 0.8 wood_out) (* 0.02 (:y p)) own)))) wood_in_ring (fract wood_ring)
		;a ring comes on slowly and ends at once
		wood_band (* (ease 0.0 0.75 wood_in_ring) (- 1.0 (ease 0.86 1.0 wood_in_ring))) wood_fine (noise3 (* p (vec3 9.0 0.5 9.0))) wood_pore (noise3 (* p (vec3 22.0 1.1 22.0))))
	(vec2 (clamp (+ (* (+ 0.2 (* 0.55 (noise3 (vec3 (* 0.45 wood_out) own 3.0)))) wood_band) (* 0.35 (- wood_fine 0.45)) (* 0.3 (ease 0.68 0.9 wood_pore))) 0.0 1.0) (ease 0.6 0.9 wood_pore)))

;stone with veins: sheets that lean, folded as the stone was, and seen where it is cut through them, the
;great ones and finer ones that run between. How much of a place is a vein, and how light it is clouded
(defun material-veins :vec2 (:vec3 p)
	(defq vein_fold (+ (* 4.4 (noise3 (* 0.13 p))) (* 1.5 (noise3 (+ (* 0.41 p) 17.0))) (* 0.35 (noise3 (+ (* 1.7 p) 5.0))))
		vein_on (+ (* 0.21 (:x p)) (* 0.09 (:y p)) (* 0.13 (:z p))) vein_by (- (* 0.1 (:x p)) (* 0.16 (:y p)) (* 0.37 (:z p)))
		vein_great (- 1.0 (abs (sin (+ vein_on vein_fold)))) vein_fine (- 1.0 (abs (sin (+ vein_by (* 1.7 vein_fold))))) vein_clouds (noise3 (+ (* 0.22 p) 60.0)) vein_much (ease 0.25 0.75 vein_clouds))
	(vec2 (clamp (+ (* 0.9 vein_much (pow vein_great 26.0)) (* 0.22 vein_much (pow vein_great 6.0)) (* 0.4 (pow vein_fine 40.0))) 0.0 1.0) (+ 0.84 (* 0.24 vein_clouds))))

;stone in bands, bent and clouded: how much of its other colour
(defun material-bands :float (:vec3 p)
	(defq band_at (* 0.5 p) band_bend (noise3 (* 0.7 band_at)) band_more (noise3 (+ (* band_at 1.9) 5.0))
		band_much (+ 0.5 (* 0.5 (sin (* 3.1 (+ (* 1.3 (:y band_at)) (* 0.5 (:x band_at)) (* 2.6 band_bend) (* 0.7 band_more)))))))
	(* (ease 0.2 0.95 band_much) (+ 0.55 (* 0.45 band_more))))

;the colour of a place in a thing, over how rough it is: the kind of material, its two colours, how
;big its grain is, 1 as it is, how rough it is, and a number of the thing's own, so no two are cut from
;the same of it
(defun material-at :vec4 (:int kind :vec3 one two p :float grain rough own)
	(defq at (+ (* p grain) (vec3 (* own 3.7) (* own 11.3) (* own 5.9))))
	(cond
		((= kind +material_wood)
			(defq wood (material-wood at own))
			(return (vec4 (mix one two (:x wood)) (+ rough (* 0.12 (:y wood))))))
		((= kind +material_veined)
			(defq veins (material-veins at))
			(return (vec4 (* (mix one two (:x veins)) (:y veins)) rough)))
		((= kind +material_banded) (return (vec4 (mix one two (material-bands at)) rough)))
		((= kind +material_grained)
			(defq speck_big (noise3 (* at 1.6)) speck_small (noise3 (+ (* at 4.7) 3.0)) speck_fleck (noise3 (+ (* at 7.3) 19.0)))
			(return (vec4 (mix (* one (+ 0.7 (* 0.6 speck_big))) two (ease 0.66 0.78 (+ (* 0.55 speck_fleck) (* 0.45 speck_small)))) rough))))
	(vec4 one rough))

;the way out of what is cut: that of the facet a place is on, so many round about y, and row after
;row of them as it leans, each between two of the row under it
(defun material-facet :vec3 (:vec3 s)
	(if (> (abs (:y s)) 0.985) (return s))
	(defq facet_row (floor (+ (/ (asin (:y s)) facet_lean) 0.5)) facet_shift (fract (* 0.5 facet_row)) facet_at (+ (/ (atan2 (:z s) (:x s)) facet_whole) (/ facet_shift facets))
		facet_round (* facet_whole (- (/ (+ (floor (* facet_at facets)) 0.5) facets) (/ facet_shift facets))) facet_up_by (* facet_row facet_lean))
	(vec3 (* (cos facet_up_by) (cos facet_round)) (sin facet_up_by) (* (cos facet_up_by) (sin facet_round))))

;the way out of a place of a thing as it is worked: s that of its shape, as the thing has it
(defun material-worked :vec3 (:int kind :vec3 p s)
	(cond
		((= kind +material_cut) (return (material-facet s)))
		((= kind +material_hammered)
			(defq at (* 1.6 p))
			(return (normalize (+ s (* 0.28 (- (vec3 (noise3 at) (noise3 (+ at 13.0)) (noise3 (+ at 29.0))) 0.5))))))
		((= kind +material_brushed) (return (normalize (+ s (* 0.1 (- (noise3 (* p (vec3 0.6 26.0 0.6))) 0.5) (vec3 0.0 1.0 0.0)))))))
	s)
