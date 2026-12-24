;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the bricks of ./brick.shader, a pixel shader for
; ./bake_brick.lisp, with lib/gpu/shaders/sky_vertex.shader over all of the
; picture. Eight bricks across and sixteen courses down, each half a brick
; along from the last, and it goes round: red and green how its face leans,
; across and down, a half for not at all, as it is rough and its edges are
; worn; blue how pale each is, and under a quarter the mortar between.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

(defvarying :vec2 screen)

(defun rough :float (:vec2 p)
	(defq x (:x p) y (:y p) f (fract p) g (* f f (- 3.0 (* 2.0 f))) i (floor p) j (+ i (vec2 1.0)) size 128.0)
	(mix (mix (lattice2 (vec2 (mod (:x i) size) (mod (:y i) size))) (lattice2 (vec2 (mod (:x j) size) (mod (:y i) size))) (:x g))
		(mix (lattice2 (vec2 (mod (:x i) size) (mod (:y j) size))) (lattice2 (vec2 (mod (:x j) size) (mod (:y j) size))) (:x g)) (:y g)))

(defun main :vec4 (:vec2 frag)
	(defq uv (vec2 (+ 0.5 (* 0.5 (:x screen))) (- 0.5 (* 0.5 (:y screen)))) course (floor (* 16.0 (:y uv)))
		p (vec2 (+ (* 8.0 (:x uv)) (* 0.5 (mod course 2.0))) (* 16.0 (:y uv))) f (fract p)
		;how far in from its edges, of a course high, that not quite straight
		wave (* 0.05 (- (rough (* 128.0 uv)) 0.5)) x (+ wave (* 2.0 (min (:x f) (- 1.0 (:x f))))) y (+ wave (min (:y f) (- 1.0 (:y f))))
		in (min x y) brick (ease 0.045 0.085 in) worn (- 1.0 (ease 0.07 0.2 in))
		own (lattice2 (vec2 (mod (floor (:x p)) 8.0) course)) fine (rough (+ (* 128.0 uv) (vec2 31.0 17.0)))
		lean (vec2 (* worn (if (< x y) (if (< (:x f) 0.5) -0.6 0.6) 0.0)) (* worn (if (< x y) 0.0 (if (< (:y f) 0.5) -0.6 0.6)))))
	(setq lean (+ (* brick lean) (* 0.3 (vec2 (- (rough (* 128.0 uv)) 0.5) (- fine 0.5)))))
	(vec4 (+ 0.5 (* 0.5 (:x lean))) (+ 0.5 (* 0.5 (:y lean))) (mix (* 0.2 fine) (+ 0.35 (* 0.5 own) (* 0.15 fine)) brick) 1.0))
