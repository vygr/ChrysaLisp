;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, how the panels of a hull are laid on the leaves it is built of,
; ./block.inc: by where a leaf stood and the way it faced, for the ring's,
; ./section_vertex.shader. A ship's are laid leaf by leaf, ./vessel.shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/kind.shader")
(import "apps/demos/fleet/kinds.inc")

(defun panel-on :float (:float r step)
	;how far round the next whole hull panel starts, from r on
	(* step (- 0.0 (floor (/ (- 0.0 r) step)))))

(defun hull-round :float (:vec3 s n :float w h mid c step)
	;how far round the hull from the edge of a side wall a place s is on a
	;face of the normal n, of a hull so wide and deep: up the +z wall from its chamfer, down the -z wall
	;from its own, its middle mid up and its chamfer c, round the outer and inner faces and their chamfers on
	;from the walls before them; an end across it
	(defq q (* c "1.4142135") e (* 2.0 (- h c)) f (* 2.0 (- w c))
		lo (- mid h) hi (+ mid h) y (:y s) z (:z s)
		;where each face of plain hull starts, from the next whole panel
		;round on, step, as ./station.inc's (station-round) lays them
		c1 (panel-on e step) f1 (panel-on (+ c1 q) step) c2 (panel-on (+ f1 f) step)
		c3 (panel-on (+ c2 q e) step) f2 (panel-on (+ c3 q) step) c4 (panel-on (+ f2 f) step))
	(cond
		((> (abs (:x n)) 0.9) (- 0.0 z))
		((< (:z n) -0.9) (- (- hi c) y))
		((> (:z n) 0.9) (- y (+ lo c)))
		((< (:y n) -0.9) (+ f1 (- w c) z))
		((> (:y n) 0.9) (- (+ f2 (- w c)) z))
		((< (:y n) 0.0)
			(if (< (:z n) 0.0) (+ c1 (* (- (+ lo c) y) "1.4142135")) (+ c2 (* (- y lo) "1.4142135"))))
		((> (:z n) 0.0) (+ c3 (* (- y (- hi c)) "1.4142135")))
		(:t (+ c4 (* (- hi y) "1.4142135")))))

(defun hull-kind :float (:vec3 n :float kind)
	;a panel of the side walls ports on its faces across the axis, the
	;rest plain hull, its edges and the bulkheads; main puts a moved
	;piece's ports out, a quarter over it, ./station_lit.shader
	(if (and (kind-from kind +face_windows) (> (abs (:z n)) 0.9)) (float +face_windows) (float +face_hull)))

