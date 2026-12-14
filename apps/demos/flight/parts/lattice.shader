;a shell of a ball, cut through by a gyroid, so it is a lattice that is
;seen into
(defconst at 0.78 thick 0.07 gaps 0.55)
(defun field :float (:vec3 p)
	(defq shell (- (abs (- (length p) at)) thick) k (* p 7.0)
		g (+ (* (sin (:x k)) (cos (:y k))) (* (sin (:y k)) (cos (:z k))) (* (sin (:z k)) (cos (:x k)))))
	(max shell (* (- (abs g) gaps) 0.1)))
