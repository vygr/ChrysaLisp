;a broadleaf's crown, and a bush's, balls run together, a little lumpy:
;how much they run together, and the lumps, how high and how many
(import "lib/gpu/shaders/sdf.shader")
(defconst blend 0.15 lumps 0.04 lump_size 9.0)
(defun ball :float (:vec3 p :float bx by bz br)
	(- (length (- p (vec3 bx by bz))) br))
(defun field :float (:vec3 p)
	(defq d 1.0)
	(setq d (smin d (ball p 0.0 0.3 0.0 0.45) blend)
		d (smin d (ball p 0.3 0.15 0.1 0.32) blend)
		d (smin d (ball p -0.25 0.2 -0.2 0.33) blend)
		d (smin d (ball p 0.05 0.5 -0.25 0.3) blend)
		d (smin d (ball p -0.1 0.0 0.3 0.3) blend))
	(+ d (* lumps (sin (* (:x p) lump_size)) (sin (* (:y p) lump_size)) (sin (* (:z p) lump_size)))))
