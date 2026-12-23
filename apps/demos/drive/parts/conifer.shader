;a conifer's crown, a cone in tiers, each drawn in at its top and ragged
;round its foot, its boughs, each tier's turned from the one under it: how
;many tiers, how wide at its foot, where its foot is, how much a tier is
;drawn in, how many boughs round it, how deep between them and how far a
;tier is turned, a cone's distance less across its slope, and how high it
;reaches, well inside the cube its field is sampled a step short of the
;faces of
(defconst tiers 4.0 wide 0.58 foot -0.75 draw 0.42 boughs 5.0 between 0.26 twist 0.9
	slant 0.8 top 0.84)
(defun field :float (:vec3 p)
	(defq y (:y p) h (clamp (/ (- y foot) (- top foot)) 0.0 1.0)
		tier (fract (* h tiers)) a (atan2 (:z p) (:x p))
		ragged (* between (- 1.0 tier) (+ 0.5 (* 0.5 (sin (+ (* a boughs) (* twist (floor (* h tiers))))))))
		r (* wide (- 1.0 h) (- 1.0 (* draw tier)) (- 1.0 ragged)))
	(max (max (* (- (length (vec2 (:x p) (:z p))) r) slant) (- foot y)) (- y top)))
