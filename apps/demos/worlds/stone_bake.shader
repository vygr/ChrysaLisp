;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the stone of ./stone.shader, a pixel shader for
; ./bake_stone.lisp, with lib/gpu/shaders/sky_vertex.shader over all of the
; picture, and it goes round. flags 1 is worn flags, each cut to no shape
; and laid by the next, so a place is of the nearest of many middles, and
; how much nearer than the next says how far it is from the joint; 0 the
; face of a standing stone, pitted and grained. Red and green how it leans,
; across and down, a half for not at all, and blue how pale it is, under a
; fifth a joint; alpha is not used.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;how many middles across, and is it flags
(definput :float many flags)

(defvarying :vec2 screen)

;noise that goes round every size cells
(defun round-noise :float (:vec2 p :float size)
	(defq i (floor p) f (- p i) g (* f f (- 3.0 (* 2.0 f))) x0 (mod (:x i) size) y0 (mod (:y i) size) x1 (mod (+ (:x i) 1.0) size) y1 (mod (+ (:y i) 1.0) size))
	(mix (mix (lattice2 (vec2 x0 y0)) (lattice2 (vec2 x1 y0)) (:x g)) (mix (lattice2 (vec2 x0 y1)) (lattice2 (vec2 x1 y1)) (:x g)) (:y g)))

(defun cloud :float (:vec2 uv :float size)
	(+ (* 0.5 (round-noise (* uv size) size)) (* 0.27 (round-noise (* uv size 2.0) (* size 2.0))) (* 0.15 (round-noise (* uv size 4.0) (* size 4.0))) (* 0.08 (round-noise (* uv size 8.0) (* size 8.0)))))

;how high the rock is, 0 to 1: lumps, grain, and pits in it
(defun rock :float (:vec2 uv)
	(- (cloud uv 12.0) (* 0.16 (ease 0.5 1.0 (round-noise (* uv 90.0) 90.0)) (ease 0.35 0.65 (round-noise (* uv 23.0) 23.0)))))

;the nearest middle and the next, of what was and the one of a cell so far
;from p's: how far each is, and the nearest's number
(defun nearer :vec3 (:vec3 was :vec2 p :float across down)
	(defq cell (+ (floor p) (vec2 across down)) w (vec2 (mod (:x cell) many) (mod (:y cell) many))
		off (- p (+ cell (vec2 (+ 0.15 (* 0.7 (lattice2 w))) (+ 0.15 (* 0.7 (lattice2 (+ w (vec2 71.0 37.0)))))))) long (length off))
	(if (< long (:x was)) (vec3 long (:x was) (lattice2 (+ w (vec2 151.0 7.0)))) (vec3 (:x was) (min long (:y was)) (:z was))))

(defun main :vec4 (:vec2 frag)
	(defq uv (vec2 (+ 0.5 (* 0.5 (:x screen))) (- 0.5 (* 0.5 (:y screen)))) d (vec2 0.002 0.0) h (rock uv)
		lean (* 2.2 (vec2 (- h (rock (+ uv (:xy d)))) (- h (rock (+ uv (:yx d)))))) tone (+ 0.3 (* 0.65 h)))
	(when (> flags 0.5)
		;not quite straight, a joint
		(defq p (+ (* many uv) (* 0.22 (vec2 (- (cloud uv 24.0) 0.5) (- (cloud (:yx uv) 24.0) 0.5)))) one (vec3 9.0 9.0 0.0))
		(setq one (nearer one p -1.0 -1.0) one (nearer one p 0.0 -1.0) one (nearer one p 1.0 -1.0)
			one (nearer one p -1.0 0.0) one (nearer one p 0.0 0.0) one (nearer one p 1.0 0.0)
			one (nearer one p -1.0 1.0) one (nearer one p 0.0 1.0) one (nearer one p 1.0 1.0))
		(defq face (ease 0.05 0.12 (- (:y one) (:x one))) turn (* 40.0 (:z one)))
		(setq lean (* face (+ (* 0.6 lean) (* 0.12 (vec2 (cos turn) (sin turn))))) tone (mix (* 0.18 h) (+ 0.22 (* 0.4 (:z one)) (* 0.36 h)) face)))
	(vec4 (clamp (+ 0.5 (:x lean)) 0.0 1.0) (clamp (+ 0.5 (:y lean)) 0.0 1.0) (clamp tone 0.0 1.0) 1.0))
