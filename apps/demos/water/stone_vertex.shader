;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Water, a stone, a vertex shader, for stone_lit.shader.
;
; A vertex where it is on the stone and its normal, stones.inc, brought
; as far to its place and normal on the level of detail coarser as how
; far off it is for its size says, lib/mesh/morph.inc, so it is the
; coarser's shape by where that takes its place and none pops; placed
; by the stone's own ways, an instance of its kind's mesh, how it lies
; on the floor under it, how it is turned about that floor's up, how big
; and where, and then by that of the view. Where it is on the stone
; itself is handed on, for its beds to stay put on it, how high in its
; beds along its own up, so they tilt with it, from a bed of its own, so
; each shows its own on top; and what is the stone's own, the light
; where it lies and what rock it is, so the pixel shader's inputs are
; the same for all stones and are packed the once a frame. All the
; stones of a kind and fineness are one draw, each an instance, carried
; by the draw.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;how the world is seen, and where from
(definput :mat4 lens)
(definput :vec3 eye)
;how far off it is drawn at all: it comes out of the water as it comes
;nearer than that, all the water's colour at it, so it never pops into
;sight and never moves; and from how far off to how far, for its size,
;it is brought to the coarser shape
(definput :float stone_reach)
(definput :vec2 morph)

(defattr :vec4 position)
(defattr :vec3 normal coarse coarse_normal)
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
(defvarying :float far bedding shown)
(defvarying :vec2 lit grain)

(defun main :vec4 ()
	;the stone from the eye, small numbers, the world's places from it;
	;how far off for its size, as the app picks the level, so far brought
	;to the coarser shape
	(defq here spot up_way way_up
		blend (clamp (/ (- (/ (length here) (+ 1.0 (length up_way))) (:x morph)) (- (:y morph) (:x morph))) 0.0 1.0)
		p (mix (:xyz position) coarse blend) n (mix normal coarse_normal blend)
		at (vec4 (+ (* way_a (:x p)) (* way_up (:y p)) (* way_b (:z p)) spot) 1.0))
	;how high in its beds, along its own up, so a level slab's beds are
	;level and a tilted piece's tilt with it, from a bed of its own, so
	;which bed is its top is its own too
	(setq bedding (+ (* seed 1.1) (* (:y p) (length up_way)))
		place (+ (:xyz at) eye)
		facing (+ (* way_a (:x n)) (* way_up (:y n)) (* way_b (:z n)))
		far (length (:xyz at))
		lit (:xy stone) grain (:zw stone)
		shown (- 1.0 (clamp (/ (- (length here) (* 0.8 stone_reach)) (* 0.2 stone_reach)) 0.0 1.0)))
	(* lens at))
