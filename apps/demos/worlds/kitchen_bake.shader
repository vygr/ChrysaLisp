;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the tiles of ./kitchen.shader, a pixel shader for
; ./bake_kitchen.lisp, with lib/gpu/shaders/sky_vertex.shader over all of
; the picture. Eight of them across and eight down, black and white by
; turns, and it goes round: red and green how the face leans, across and
; down, a half for not at all, as an edge is rounded and none is laid quite
; flat; blue how pale it is, a white one with veins in it, a black one with
; a few, and the grey between them.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

(defvarying :vec2 screen)

(defun main :vec4 (:vec2 frag)
	(defq p (* 8.0 (vec2 (+ 0.5 (* 0.5 (:x screen))) (- 0.5 (* 0.5 (:y screen))))) i (floor p) f (fract p)
		x (min (:x f) (- 1.0 (:x f))) y (min (:y f) (- 1.0 (:y f))) in (min x y)
		face (ease 0.018 0.03 in) edge (- 1.0 (ease 0.025 0.075 in)) white (mod (+ (:x i) (:y i)) 2.0)
		own (lattice2 (+ i (vec2 3.0 17.0))) other (lattice2 (+ i (vec2 41.0 5.0)))
		;the veins, each tile's its own, cut from another place of the stone
		q (+ (* 2.2 f) (vec2 (* 37.0 own) (* 53.0 other))) bend (vec2 (noise2 (* 2.0 q)) (noise2 (+ (vec2 9.0 4.0) (* 2.0 q))))
		vein (- 1.0 (ease 0.0 0.09 (abs (- (noise2 (+ (* 1.3 q) (* 1.6 bend))) 0.5)))) cloud (noise2 (+ (* 1.7 q) bend))
		tone (mix (+ 0.03 (* 0.03 own) (* 0.10 vein (ease 0.5 0.8 cloud))) (- (+ 0.84 (* 0.1 own)) (* 0.26 vein (ease 0.3 0.8 cloud)) (* 0.05 cloud)) white)
		lean (+ (* edge face (if (< x y) (vec2 (if (< (:x f) 0.5) -0.7 0.7) 0.0) (vec2 0.0 (if (< (:y f) 0.5) -0.7 0.7)))) (* 0.05 (vec2 (- own 0.5) (- other 0.5)))))
	(vec4 (+ 0.5 (* 0.5 (:x lean))) (+ 0.5 (* 0.5 (:y lean))) (mix 0.36 tone face) 1.0))
