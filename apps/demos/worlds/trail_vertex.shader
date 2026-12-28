;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the light a ball leaves behind it, a vertex shader for
; ./trail.shader: an instance of ./trail.inc's (trail-mesh) for each piece of
; its way, that stands on the floor from the one place to the other, and
; goes down into it as it gets old. The glow about it is a disc for each
; piece, at its middle, as strong as the piece is long: they add up to the
; same all along it, round a corner too, and to more where it goes over itself.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/kind.shader")
(import "./marks.inc")

(definput :mat4 lens)
(definput :vec3 eye)
;how far down the level is
(definput :float down)

;how far along, to which side, how high up, and which part, +trail_part
(defattr :vec4 corner)

;where the ball was and where it was next, and how much of it is left there,
;1 to 0; and the way to the side of it, level, and the way
;up it, at each
(definstance :vec4 from to sides)
(definstance :vec3 up_from up_to)

(defvarying :vec3 on)
(defvarying :float left part)

;as tall as the ball, and a little, and how far its foot is under its middle
(defconst tall 0.46 foot 0.215 half 0.024)
;how far the glow goes, and how strong it is for a piece 1 long: that at the
;foot of it, wide, and that at its top, near
(defconst wide_far 0.42 wide_strong 1.5 near_far 0.17 near_strong 5.0)

(defun main :vec4 ()
	(defq at (mix from to (:x corner)) glow (kind-to (:w corner) +trail_part_glow) side (mix (:xy sides) (:zw sides) (:x corner)) up (normalize (mix up_from up_to (:x corner))) rest (clamp (:w at) 0.0 1.0) tail (min 1.0 (* 2.4 rest)) old (* tail tail (- 3.0 (* 2.0 tail)))
		high (* tall (pow rest 0.25) (if glow (mix 0.4 1.0 (:z corner)) (:z corner))) along (- (* 2.0 (:x corner)) 1.0)
		middle (if glow (+ (* 0.5 (+ (:xyz from) (:xyz to))) (* (- high foot) (normalize (+ up_from up_to)))) (+ (:xyz at) (* (- high foot) up)))
		flat (if glow (+ (:xz middle) (* (mix wide_far near_far (:z corner)) (vec2 along (:y corner)))) (+ (:xz middle) (* half (mix 0.2 1.0 old) (:y corner) side)))
		where (vec3 (:x flat) (- (:y middle) down) (:y flat)))
	;what is in the ball is not to hide the rest from the ball's own eye
	(setq on (vec3 along (:y corner) (:z corner)) left (* old (clamp (/ (- (length (- where eye)) 0.22) 0.12) 0.0 1.0)) part (:w corner))
	(when glow (setq left (* left (mix wide_strong near_strong (:z corner)) (length (- (:xyz to) (:xyz from))))))
	(* lens (vec4 where 1.0)))
