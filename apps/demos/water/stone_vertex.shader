;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Water, a stone, a vertex shader, for stone_lit.shader.
;
; A vertex where it is on the stone and its normal, stones.inc, placed
; by the stone's own ways, an instance of its kind's mesh, how it lies on the floor under it, how it is
; turned about that floor's up, how big and where, and then by that of
; the view. Where it is on the stone itself is handed on, for its beds
; to stay put on it, how high in its beds along its own up, so they
; tilt with it, from a bed of its own, so each shows its own on top; and what is the stone's own, the light where it
; lies and what rock it is, so the pixel shader's inputs are the same
; for all stones and are packed the once a frame. All the stones of a
; kind and fineness are one draw, each an instance, carried by the draw.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;how the world is seen, and where from
(definput :mat4 lens)
(definput :vec3 eye)
;how far off it is drawn at all: it comes out of the water as it comes
;nearer than that, all the water's colour at it, so it never pops into
;sight and never moves
(definput :float stone_reach)

(defattr :vec4 position)
(defattr :vec3 normal)
;each stone an instance of its kind's mesh, (definstance), its own: the
;three ways of its matrix, how it lies, is turned and sized, the sun's and
;the sky's light where it lies, 0 sandstone or 1 basalt, how high the
;floor is under it, its own number, 0 to 1, for which of its beds is on
;top, and where it is from the eye
(definstance :vec3 way_a way_up way_b)
(definstance :vec4 stone)
(definstance :float seed)
(definstance :vec3 spot)

(defvarying :vec3 place facing)
(defvarying :float far)
(defvarying :vec2 lit grain)
(defvarying :float bedding shown)

(defun main :vec4 ()
	;the stone from the eye, small numbers, the world's places from it
	(defq here spot up_way way_up
		at (vec4 (+ (* way_a (:x position)) (* way_up (:y position)) (* way_b (:z position)) spot) 1.0))
	;how high in its beds, along its own up, so a level slab's beds are
	;level and a tilted piece's tilt with it, from a bed of its own, so
	;which bed is its top is its own too
	(setq bedding (+ (* seed 1.1) (* (:y position) (length up_way)))
		place (+ (:xyz at) eye)
		facing (+ (* way_a (:x normal)) (* way_up (:y normal)) (* way_b (:z normal)))
		far (length (:xyz at))
		lit (:xy stone) grain (:zw stone)
		shown (- 1.0 (clamp (/ (- (length here) (* 0.8 stone_reach)) (* 0.2 stone_reach)) 0.0 1.0)))
	(* lens at))
