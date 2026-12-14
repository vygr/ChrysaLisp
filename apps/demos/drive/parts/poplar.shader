;a poplar's crown, a tall thin egg: how wide, how tall and where its middle is
(defconst wide 0.24 tall 0.62 mid 0.2)
(defun field :float (:vec3 p)
	(* (- (length (/ (- p (vec3 0.0 mid 0.0)) (vec3 wide tall wide))) 1.0) wide))
