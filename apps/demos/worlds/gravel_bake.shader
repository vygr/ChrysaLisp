;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the gravel and the leaves of ./gravel.shader, a pixel shader for
; ./bake_gravel.lisp, with lib/gpu/shaders/sky_vertex.shader over all of
; the picture. It goes round, across and down: many of them across, each in
; a cell of a lattice, not in its middle, and a place is of the nearest.
; Red and green how that one leans there, across and down, a half for not
; at all; blue how pale it is, dark where one goes under the next.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;how many across, and are they leaves, 1, long and lying every way, or
;stones, 0
(definput :float many leafy)

(defvarying :vec2 screen)

;the nearer of what was, and the one of a cell so far from that p is in:
;the way from its middle to p, how far that is, and its number
(defun nearer :vec4 (:vec4 was :vec2 p :float across down)
	(defq cell (+ (floor p) (vec2 across down)) w (vec2 (mod (:x cell) many) (mod (:y cell) many))
		off (- p (+ cell (vec2 (+ 0.2 (* 0.6 (lattice2 w))) (+ 0.2 (* 0.6 (lattice2 (+ w (vec2 71.0 37.0))))))))
		a (* 6.2832 (lattice2 (+ w (vec2 13.0 113.0)))) long (* (length off) (+ 1.0 (* leafy 0.9 (abs (sin (- (atan2 (:y off) (:x off)) a)))))))
	(if (< long (:z was)) (vec4 off long (lattice2 (+ w (vec2 151.0 7.0)))) was))

(defun main :vec4 (:vec2 frag)
	(defq p (* many (vec2 (+ 0.5 (* 0.5 (:x screen))) (- 0.5 (* 0.5 (:y screen))))) one (vec4 0.0 0.0 9.0 0.0))
	(setq one (nearer one p -1.0 -1.0) one (nearer one p 0.0 -1.0) one (nearer one p 1.0 -1.0)
		one (nearer one p -1.0 0.0) one (nearer one p 0.0 0.0) one (nearer one p 1.0 0.0)
		one (nearer one p -1.0 1.0) one (nearer one p 0.0 1.0) one (nearer one p 1.0 1.0))
	(defq out (ease 0.1 0.75 (:z one)) turn (* 40.0 (:w one))
		;a stone falls away to its edge, a leaf lies as it will
		lean (+ (* (:xy one) (mix 1.5 0.6 leafy)) (* (mix 0.18 0.75 leafy) (vec2 (cos turn) (sin turn)))))
	(vec4 (clamp (+ 0.5 (* 0.5 (:x lean))) 0.0 1.0) (clamp (+ 0.5 (* 0.5 (:y lean))) 0.0 1.0) (* (+ 0.45 (* 0.55 (:w one))) (- 1.0 (* 0.85 out))) 1.0))
