;a triangle, its nose ahead, thicker to its middle, a step round its edge,
;a dome, and a ridge from the dome to each corner
(import "apps/demos/flight/parts/craft.shader")
(defconst side 0.866 edge_at 0.42 hull_rise 0.08 deck_in 0.09 deck_up 0.04 deck_thick 0.06
	ridge_from 0.12 ridge_to 0.03 ridge_thick 0.035 ridge_blend 0.03 dome_squash 1.4)
(defun ridge :float (:vec3 p :float cx cz)
	(- (segment p (vec3 0.0 ridge_from 0.0) (vec3 cx ridge_to cz)) ridge_thick))
(defun field :float (:vec3 p)
	(defq x (:x p) y (:y p) z (:z p)
		edge (- (max (neg z) (max (+ (* x (neg side)) (* z 0.5)) (+ (* x side) (* z 0.5)))) edge_at)
		in (clamp (/ (neg edge) edge_at) 0.0 1.0)
		hull (max edge (- (abs y) (+ 0.05 (* hull_rise in))))
		deck (max (+ edge deck_in) (- (abs (- y deck_up)) (+ deck_thick (* 0.1 in))))
		d (min hull deck))
	(setq d (smin d (ridge p 0.0 0.76) ridge_blend)
		d (smin d (ridge p 0.66 -0.38) ridge_blend)
		d (smin d (ridge p -0.66 -0.38) ridge_blend))
	(smin d (- (length (vec3 x (* (- y 0.1) dome_squash) z)) 0.2) 0.05))
