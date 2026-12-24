;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the wood of ./wood.shader, a pixel shader for ./bake_wood.lisp,
; with lib/gpu/shaders/sky_vertex.shader over all of the picture. Four cells
; across and as many down, and it goes round: red the floor, eight rows of
; boards, dark at their seams; green one long grain; blue how one board
; differs from another.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

(defvarying :vec2 screen)

(defconst rows 8.0 boards 2.0)

;noise that goes round after so many of its lattice each way
(defun round-noise :float (:vec2 p size)
	(defq i (floor p) j (+ i (vec2 1.0)) t (fract p) f (* t t (- 3.0 (* 2.0 t)))
		x0 (mod (:x i) (:x size)) x1 (mod (:x j) (:x size)) y0 (mod (:y i) (:y size)) y1 (mod (:y j) (:y size)))
	(mix (mix (lattice2 (vec2 x0 y0)) (lattice2 (vec2 x1 y0)) (:x f))
		(mix (lattice2 (vec2 x0 y1)) (lattice2 (vec2 x1 y1)) (:x f)) (:y f)))

;the grain of a wood along x, at a place of the picture, 0 to 1, own
;which tree it is of
(defun grain :float (:vec2 uv :float own)
	(defq q (+ uv (vec2 (* own 0.37) (* own 0.61)))
		bend (+ (* 0.05 (round-noise (* q (vec2 3.0 5.0)) (vec2 3.0 5.0))) (* 0.012 (round-noise (* q (vec2 8.0 24.0)) (vec2 8.0 24.0))))
		v (+ (:y q) bend)
		year (fract (* v 26.0)) ring (- 1.0 (* 0.55 (ease 0.45 0.95 year) (- 1.0 (ease 0.95 1.0 year))))
		fine (round-noise (vec2 (* (:x q) 12.0) (* v 256.0)) (vec2 12.0 256.0))
		pore (ease 0.72 0.9 (round-noise (vec2 (* (:x q) 40.0) (* v 400.0)) (vec2 40.0 400.0)))
		wide (round-noise (* q (vec2 2.0 9.0)) (vec2 2.0 9.0)))
	(clamp (- (* ring (+ 0.42 (* 0.28 fine) (* 0.42 wide))) (* 0.2 pore)) 0.0 1.0))

(defun main :vec4 (:vec2 frag)
	(defq uv (vec2 (+ 0.5 (* 0.5 (:x screen))) (- 0.5 (* 0.5 (:y screen))))
		row (floor (* (:y uv) rows)) in_y (fract (* (:y uv) rows))
		along (+ (* (:x uv) boards) (* 0.5 (mod row 2.0)) (* 0.21 (mod row 3.0))) board (mod (floor along) boards) in_x (fract along)
		own (lattice2 (vec2 (+ (* row 7.0) 3.0) (+ (* board 13.0) 5.0)))
		;the seams, a hair of dark either side
		edge (min (/ (min in_y (- 1.0 in_y)) rows) (/ (min in_x (- 1.0 in_x)) boards))
		seam (ease 0.0004 0.0028 edge))
	(vec4 (* seam (grain uv (floor (* own 17.0)))) (grain uv 0.0) own 1.0))
