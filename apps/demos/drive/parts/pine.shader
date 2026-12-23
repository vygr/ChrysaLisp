;a pine's crown, as a Scots pine's: flat clumps high up a bare trunk, the
;biggest at the top, each half as tall as it is wide or less
(import "lib/gpu/shaders/sdf.shader")
(defconst blend 0.06 flat 2.1 lumps 0.05 lump_size 9.0)
(defun clump :float (:vec3 p :float cx cy cz cr)
	(/ (- (length (* (- p (vec3 cx cy cz)) (vec3 1.0 flat 1.0))) cr) flat))
(defun field :float (:vec3 p)
	(defq d (clump p 0.04 0.62 0.0 0.44))
	(setq d (smin d (clump p 0.36 0.4 0.14 0.34) blend)
		d (smin d (clump p -0.34 0.42 -0.12 0.36) blend)
		d (smin d (clump p -0.08 0.2 0.32 0.26) blend)
		d (smin d (clump p 0.1 0.26 -0.34 0.26) blend))
	(+ d (* lumps (sin (* (:x p) lump_size)) (sin (* (:z p) lump_size)))))
