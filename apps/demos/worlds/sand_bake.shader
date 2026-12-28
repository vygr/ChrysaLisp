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

;how high a ripple is at a place, 0 to 1: long up the one side of it, and
;short down the other
(defun ripple :float (:vec2 uv)
	(defq wander (+ (* 2.6 (round-noise (* uv 5.0) (vec2 5.0))) (* 0.9 (round-noise (* uv 14.0) (vec2 14.0))))
		way (fract (+ (* many (:y uv)) wander)) deep (+ 0.35 (* 0.65 (round-noise (+ (vec2 3.0 1.0) (* uv 7.0)) (vec2 7.0)))))
	(* deep (if (< way 0.68) (ease 0.0 0.68 way) (- 1.0 (ease 0.68 1.0 way)))))

(defun main :vec4 (:vec2 frag)
	(defq uv (vec2 (+ 0.5 (* 0.5 (:x screen))) (- 0.5 (* 0.5 (:y screen)))) d (vec2 0.0015 0.0) h (ripple uv)
		grain (round-noise (* uv 340.0) (vec2 340.0)) coarse (round-noise (* uv 150.0) (vec2 150.0))
		lean (+ (* 0.75 (vec2 (- h (ripple (+ uv (:xy d)))) (- h (ripple (+ uv (:yx d)))))) (* 0.13 (vec2 (- grain 0.5) (- coarse 0.5)))))
	(vec4 (clamp (+ 0.5 (:x lean)) 0.0 1.0) (clamp (+ 0.5 (:y lean)) 0.0 1.0) (clamp (+ 0.34 (* 0.22 h) (* 0.28 grain) (* 0.16 coarse)) 0.0 1.0) h))
