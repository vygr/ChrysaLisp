;a saucer: a hull flat and round, a rim round its edge, and a dome on top
(import "apps/demos/flight/parts/craft.shader")
(defconst wide 0.92 thick 0.17 rim_at 0.8 rim_drop 0.02 rim_thick 0.09 dome 0.33 rim_blend 0.08 dome_blend 0.14)
(defun field :float (:vec3 p)
	(defq r (length (vec2 (:x p) (:z p)))
		hull (* (- (length (/ p (vec3 wide thick wide))) 1.0) thick)
		rim (- (length (vec2 (- r rim_at) (+ (:y p) rim_drop))) rim_thick)
		cap (- (length (- p (vec3 0.0 0.1 0.0))) dome))
	(smin (smin hull rim rim_blend) cap dome_blend))
