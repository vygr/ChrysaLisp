;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Water, a clump of weed, a vertex shader, for weed_lit.shader.
;
; A vertex where it is on the clump and its normal, weeds.inc, placed
; by the clump's own ways, an instance of its kind's mesh, all of a kind
; and fineness one draw, upright on the floor under it, turned and
; sized, and then by that of the view. It sways in the swell: the
; higher up a blade, the more, the square of how high, as a wave that
; travels over the seabed, so clumps near each other sway together a
; little apart, a slower roll under it. As the stones do, it comes out
; of the water as it comes nearer than how far off it is drawn, all the
; water's colour at that, so it never pops into sight.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;how the world is seen, and where from
(definput :mat4 lens)
(definput :vec3 eye)
;how far off it is drawn at all, and the time, seconds, the swell goes by
(definput :float stone_reach time)

(defattr :vec4 position)
(defattr :vec3 normal)
;each clump an instance of its kind's mesh, (definstance), its own: the
;three ways of its matrix, upright, turned and sized, the sun's and
;the sky's light where it grows, 0 kelp or 1 grass, how high the
;floor is under it, its own number, not used, and where it is from the eye
(definstance :vec3 way_a way_up way_b)
(definstance :vec4 stone)
(definstance :float seed)
(definstance :vec3 spot)

(defvarying :vec3 place facing)
(defvarying :float far)
(defvarying :vec2 lit grain)
(defvarying :float shown)

;the way the swell goes, across the seabed
(defconst swell_way (vec3 0.8 0.0 0.6))

(defun main :vec4 ()
	;the model from the eye, small numbers, the world's places from it
	(defq here spot centre (+ here eye) up_way way_up
		tall (length up_way) h (:y position)
		;the swell where the clump is, and the roll under it
		phase (- (* (dot centre swell_way) 0.12) (* time 0.9))
		sway (* (+ (sin phase) (* 0.35 (sin (+ (* phase 2.3) 1.7)))) h h tall 0.22)
		roll (* (sin (+ (* time 0.6) (* (:x centre) 0.3) (* (:z centre) 0.2))) h h tall 0.08)
		at (vec4 (+ (* way_a (:x position)) (* way_up (:y position)) (* way_b (:z position)) spot
			(* swell_way sway) (vec3 (* roll (:z swell_way)) 0.0 (* roll (- 0.0 (:x swell_way))))) 1.0))
	(setq place (+ (:xyz at) eye)
		facing (+ (* way_a (:x normal)) (* way_up (:y normal)) (* way_b (:z normal)))
		far (length (:xyz at))
		lit (:xy stone) grain (vec2 (:z stone) h)
		shown (- 1.0 (clamp (/ (- (length here) (* 0.8 stone_reach)) (* 0.2 stone_reach)) 0.0 1.0)))
	(* lens at))
