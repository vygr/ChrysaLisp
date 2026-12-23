;a birch's crown, tall, thin and light, its boughs hanging: balls one over
;another to either side of its trunk, longer than they are wide, and the
;lumps, how high and how many
(import "lib/gpu/shaders/sdf.shader")
(defconst blend 0.08 long 0.62 lumps 0.05 lump_size 11.0)
(defun hang :float (:vec3 p :float cx cy cz cr)
	(- (length (* (- p (vec3 cx cy cz)) (vec3 1.0 long 1.0))) cr))
(defun field :float (:vec3 p)
	(defq d (hang p 0.02 0.5 0.0 0.22))
	(setq d (smin d (hang p 0.17 0.2 0.08 0.22) blend)
		d (smin d (hang p -0.16 0.12 -0.1 0.24) blend)
		d (smin d (hang p -0.04 -0.08 0.19 0.2) blend)
		d (smin d (hang p 0.1 -0.12 -0.17 0.19) blend))
	(+ d (* lumps (sin (* (:x p) lump_size)) (sin (* (:y p) lump_size)) (sin (* (:z p) lump_size)))))
