;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the steel of ./steel.shader, a pixel shader for
; ./bake_steel.lisp, with lib/gpu/shaders/sky_vertex.shader over all of the
; picture. Four cells across and as many down, and it goes round: red how a
; sheet was brushed, along x, and its scratches; green where rust takes
; first; blue how one patch of rust differs from another.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

(defvarying :vec2 screen)

;noise of a size, and half as much of twice as fine, four deep, 0 to 1
(defun cloud :float (:vec2 uv :float size)
	(/ (+ (round-noise (* uv size) (vec2 size)) (* 0.5 (round-noise (* uv size 2.0) (vec2 (* size 2.0))))
		(* 0.25 (round-noise (* uv size 4.0) (vec2 (* size 4.0)))) (* 0.125 (round-noise (* uv size 8.0) (vec2 (* size 8.0))))) 1.875))

(defun main :vec4 (:vec2 frag)
	(defq uv (vec2 (+ 0.5 (* 0.5 (:x screen))) (- 0.5 (* 0.5 (:y screen))))
		fine (round-noise (* uv (vec2 10.0 512.0)) (vec2 10.0 512.0)) broad (round-noise (* uv (vec2 4.0 96.0)) (vec2 4.0 96.0))
		;a few long scratches, each way
		bend (* 0.02 (round-noise (* uv 5.0) (vec2 5.0)))
		one (ease 0.93 0.98 (round-noise (vec2 (* (:x uv) 3.0) (* (+ (:y uv) bend) 140.0)) (vec2 3.0 140.0)))
		two (ease 0.94 0.99 (round-noise (vec2 (* (+ (:x uv) bend) 150.0) (* (:y uv) 5.0)) (vec2 150.0 5.0))))
	(vec4 (clamp (+ (* 0.55 fine) (* 0.35 broad) (* 0.5 one) (* 0.35 two)) 0.0 1.0) (cloud uv 6.0) (cloud (+ uv (vec2 0.37 0.61)) 24.0) 1.0))
