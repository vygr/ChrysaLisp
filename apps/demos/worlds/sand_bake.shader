;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the sand of ./sand.shader, a pixel shader for ./bake_sand.lisp,
; with lib/gpu/shaders/sky_vertex.shader over all of the picture, and it
; goes round: ripples the wind has left, that wander, run together and
; part, and the grains on them. Red and green how it leans, across and
; down, a half for not at all, and blue how pale it is; alpha is how high
; the ripple is there.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;how many ripples down it
(definput :float many)

(defvarying :vec2 screen)

;noise that goes round every size cells
(defun round-noise :float (:vec2 p :float size)
	(defq i (floor p) f (- p i) g (* f f (- 3.0 (* 2.0 f))) x0 (mod (:x i) size) y0 (mod (:y i) size) x1 (mod (+ (:x i) 1.0) size) y1 (mod (+ (:y i) 1.0) size))
	(mix (mix (lattice2 (vec2 x0 y0)) (lattice2 (vec2 x1 y0)) (:x g)) (mix (lattice2 (vec2 x0 y1)) (lattice2 (vec2 x1 y1)) (:x g)) (:y g)))

;how high a ripple is at a place, 0 to 1: long up the one side of it, and
;short down the other
(defun ripple :float (:vec2 uv)
	(defq wander (+ (* 2.6 (round-noise (* uv 5.0) 5.0)) (* 0.9 (round-noise (* uv 14.0) 14.0)))
		way (fract (+ (* many (:y uv)) wander)) deep (+ 0.35 (* 0.65 (round-noise (+ (vec2 3.0 1.0) (* uv 7.0)) 7.0))))
	(* deep (if (< way 0.68) (ease 0.0 0.68 way) (- 1.0 (ease 0.68 1.0 way)))))

(defun main :vec4 (:vec2 frag)
	(defq uv (vec2 (+ 0.5 (* 0.5 (:x screen))) (- 0.5 (* 0.5 (:y screen)))) d (vec2 0.0015 0.0) h (ripple uv)
		grain (round-noise (* uv 340.0) 340.0) coarse (round-noise (* uv 150.0) 150.0)
		lean (+ (* 0.75 (vec2 (- h (ripple (+ uv (:xy d)))) (- h (ripple (+ uv (:yx d)))))) (* 0.13 (vec2 (- grain 0.5) (- coarse 0.5)))))
	(vec4 (clamp (+ 0.5 (:x lean)) 0.0 1.0) (clamp (+ 0.5 (:y lean)) 0.0 1.0) (clamp (+ 0.34 (* 0.22 h) (* 0.28 grain) (* 0.16 coarse)) 0.0 1.0) h))
