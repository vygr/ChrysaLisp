;a ball, flattened to an egg, a light or a core
(defconst squash 0.6 size 0.9)
(defun field :float (:vec3 p)
	(* (- (length (vec3 (:x p) (/ (:y p) squash) (:z p))) size) squash))
